# Units in long-format trait sources.
#
# Several trait databases store one row per measurement with the unit in its own
# column, and contributors record the same trait in different units: colony
# height in cm, m, mm and ft. A per-species median is only meaningful once the
# records of a trait share one unit.

# Size of each unit in SI, with its exponents of length, mass and time.
.unit_table <- local({
  u <- function(size, L = 0, M = 0, T = 0) c(size, L, M, T)
  year <- 365.25 * 86400
  list(
    um = u(1e-6, 1), mm = u(1e-3, 1), cm = u(1e-2, 1), m = u(1, 1),
    km = u(1e3, 1), ft = u(0.3048, 1), "in" = u(0.0254, 1),
    fm = u(1.8288, 1),
    ml = u(1e-6, 3), l = u(1e-3, 3),
    ug = u(1e-9, 0, 1), mg = u(1e-6, 0, 1), g = u(1e-3, 0, 1),
    kg = u(1, 0, 1),
    s = u(1, 0, 0, 1), min = u(60, 0, 0, 1), h = u(3600, 0, 0, 1),
    d = u(86400, 0, 0, 1), day = u(86400, 0, 0, 1),
    week = u(7 * 86400, 0, 0, 1), month = u(year / 12, 0, 0, 1),
    yr = u(year, 0, 0, 1), year = u(year, 0, 0, 1),
    n = u(1), unit = u(1)
  )
})

#' Read a unit such as "mm per 6 months^-1" as a size and a dimension
#'
#' A unit is a product of terms, each a unit symbol with an optional multiplier
#' ("6months") and an optional exponent ("^-1", "-3").
#' @param x Character(1).
#' @return Numeric vector of the size in SI and the exponents of length, mass
#'   and time, or `NULL` when a term is not a known unit.
#' @noRd
.parse_unit <- function(x) {
  x <- gsub("\u00b5|\u03bc", "u", .to_utf8(x))
  x <- gsub("\\s+\\^", "^", tolower(trimws(x)))
  x <- gsub("\\bper\\b", " ", x)
  x <- gsub("([0-9.])\\s+(?=[a-z])", "\\1", x, perl = TRUE)
  terms <- strsplit(trimws(x), "\\s+")[[1L]]
  if (!length(terms) || !nzchar(terms[1L])) return(NULL)
  out <- c(1, 0, 0, 0)
  for (term in terms) {
    m <- regmatches(term, regexec(
      "^([0-9]+(?:\\.[0-9]+)?)?([a-z]+)\\.?(?:\\^?(-?[0-9]))?$", term,
      perl = TRUE))[[1L]]
    if (!length(m)) return(NULL)
    unit <- .unit_table[[m[3L]]]
    if (is.null(unit)) unit <- .unit_table[[sub("s$", "", m[3L])]]
    if (is.null(unit)) return(NULL)
    times <- if (nzchar(m[2L])) as.numeric(m[2L]) else 1
    power <- if (nzchar(m[4L])) as.numeric(m[4L]) else 1
    out[1L]  <- out[1L] * (times * unit[1L])^power
    out[-1L] <- out[-1L] + power * unit[-1L]
  }
  out
}

#' Factor that converts values from one unit to another
#' @param from Character vector of units.
#' @param to Character(1), a unit `.parse_unit()` reads.
#' @return Numeric vector, `NA` where a unit measures something else than `to`.
#' @noRd
.unit_factor <- function(from, to) {
  target <- .parse_unit(to)
  known <- unique(from)
  f <- vapply(known, function(u) {
    p <- .parse_unit(u)
    if (is.null(p) || any(p[-1L] != target[-1L])) return(NA_real_)
    p[1L] / target[1L]
  }, numeric(1L), USE.NAMES = FALSE)
  f[match(from, known)]
}

#' Bring every numeric record of a trait to one unit
#'
#' The target is the unit named in `target` for that trait, otherwise the unit
#' most of its numeric records carry. Records in a unit of the same dimension
#' are converted; records in a unit that measures something else (a growth rate
#' in g per year beside one in mm per year) are dropped, since they cannot be
#' pooled with the rest. A record without a unit is kept as given. Traits whose
#' target is not a physical unit (a percentage, a code, a category) are left
#' alone.
#'
#' @param long data.frame with `trait`, `value` and `unit`.
#' @param target Named character, trait label to unit.
#' @return `long` with converted `value`, without the `unit` column.
#' @noRd
.harmonise_units <- function(long, target = character(0)) {
  unit  <- trimws(.to_utf8(long$unit))
  unit[is.na(unit)] <- ""
  trait <- .to_utf8(long$trait)
  value <- suppressWarnings(as.numeric(long$value))
  row_used <- !is.na(value) & nzchar(unit)
  keep <- rep(TRUE, nrow(long))
  for (rows in split(which(row_used), trait[row_used])) {
    tr <- trait[rows[1L]]
    to <- if (tr %in% names(target)) {
      target[[tr]]
    } else {
      n <- table(unit[rows])
      sort(names(n)[n == max(n)], method = "radix")[1L]
    }
    if (all(unit[rows] == to) || is.null(.parse_unit(to))) next
    f <- .unit_factor(unit[rows], to)
    keep[rows] <- !is.na(f)
    change <- !is.na(f) & f != 1
    long$value[rows[change]] <- as.character(
      signif(value[rows[change]] * f[change], 12L))
  }
  long$unit <- NULL
  long[keep, , drop = FALSE]
}
