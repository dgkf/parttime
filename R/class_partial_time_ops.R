# methods  getGroupMembers("Arith")
# methods  getGroupMembers("Compare")
# methods  getGroupMembers("Logic")

compare_matrices <- function(x1, x2) {
  # greater: 1, equal: 0, less than: -1
  (x1 > x2) * 2 - 1 + (x1 == x2)
}



# cumulative sum along each row, which `apply()` cannot give for no rows
row_cumsum <- function(x) {
  for (i in seq_len(ncol(x))[-1]) x[, i] <- x[, i] + x[, i - 1]
  x
}



compare_timespans <- function(x1, x2) {
  # determine index of "inclusive" field
  inc <- .i(x1, 2, "inclusive")

  # flags for records where timespan intersection comparison is inclusive
  inc1 <- x1[, inc, 1] & x2[, inc, 2]
  inc2 <- x1[, inc, 2] & x2[, inc, 1]

  # integer array with dimensions omitting ub and 'inclusive' field
  a <- b <- array(0L, dim = dim(x1)[1:2] - c(0, 1))

  # upper and lower bounds of each timespan
  x1_lb <- extract(x1, , -inc, 1, drop = 3)
  x1_ub <- extract(x1, , -inc, 2, drop = 3)
  x2_lb <- extract(x2, , -inc, 1, drop = 3)
  x2_ub <- extract(x2, , -inc, 2, drop = 3)

  a <- compare_matrices(x1_lb, x2_ub)
  a[!inc1 & col(a) == apply(a, 1, Position, f = Negate(is.na), right = TRUE) & a == 0] <- 1
  a[col(a) > apply(a != 0, 1, Position, f = isTRUE)] <- 0
  a <- row_cumsum(a)

  b <- compare_matrices(x1_ub, x2_lb)
  b[!inc2 & col(b) == apply(b, 1, Position, f = Negate(is.na), right = TRUE) & b == 0] <- -1
  b[col(b) > apply(b != 0, 1, Position, f = isTRUE)] <- 0
  b <- row_cumsum(b)

  # The sign of x1 - x2 at each resolution, as the least and the greatest it
  # can be.  A tie settles nothing before the last column; in the last column
  # it is two inclusive bounds that meet, so the values can be equal there.
  last <- col(a) == ncol(a)
  list(
    least = ifelse(a > 0, 1, ifelse(last & a == 0, 0, -1)),
    greatest = ifelse(b < 0, -1, ifelse(last & b == 0, 0, 1))
  )
}




compare_gmt_timespans <- function(e1, e2) {
  drop_cols <- .i(vctrs::field(e1, "tmspn_arr"), 2, "tzhour", "tzmin")
  last1 <- latest_in_span(e1)
  last2 <- latest_in_span(e2)

  e1 <- extract(vctrs::field(to_gmt(e1), "tmspn_arr"), , -drop_cols, , drop = FALSE)
  e2 <- extract(vctrs::field(to_gmt(e2), "tmspn_arr"), , -drop_cols, , drop = FALSE)
  signs <- compare_timespans(e1, e2)

  # Before the last column, the values are compared truncated to the field of
  # the column: each is the set of whole years (months, ...) its times fall in,
  # from the first time of the timespan to its last, so "2019" is before
  # "2020" by year and "2019-05" equals "2019-06" there.  The last column
  # compares the times themselves.
  fields <- colnames(e1)[colnames(e1) != "inclusive"]
  lb1 <- extract(e1, , fields, "lb", drop = 3)
  lb2 <- extract(e2, , fields, "lb", drop = 3)
  last1 <- last1[, fields, drop = FALSE]
  last2 <- last2[, fields, drop = FALSE]
  before_last <- seq_len(length(fields) - 1L)
  signs$least[, before_last] <- truncated_signs(lb1, last2)[, before_last]
  signs$greatest[, before_last] <- truncated_signs(last1, lb2)[, before_last]
  signs
}

# The last time in each completed timespan, in UTC: its end where the end is
# inclusive, and a microsecond before it where it is not, but never before
# its start: an empty timespan [t, t) has t as its last time too.
latest_in_span <- function(x) {
  arr <- vctrs::field(x, "tmspn_arr")
  ub <- extract(arr, , datetime_parts, "ub", drop = 3)
  exclusive <- arr[, "inclusive", "ub"] == 0
  ub[exclusive, "sec"] <- ub[exclusive, "sec"] - 1e-6
  later_of(to_gmt(ub), to_gmt(extract(arr, , datetime_parts, "lb", drop = 3)))
}

# Row by row, the later of two complete field matrices in UTC
later_of <- function(a, b) {
  fields <- setdiff(datetime_parts, "tzhour")
  sign <- truncated_signs(a[, fields, drop = FALSE], b[, fields, drop = FALSE])
  before <- which(sign[, length(fields)] < 0)
  a[before, ] <- b[before, ]
  a
}

# The sign of `a - b`, row by row, with both truncated to each column in turn:
# the sign at the first column where they differ, from that column on, and 0
# before it.
truncated_signs <- function(a, b) {
  d <- sign(a - b)
  out <- d
  out[] <- 0
  settled <- rep(FALSE, nrow(d))
  for (j in seq_len(ncol(d))) {
    now <- !settled & d[, j] != 0
    out[, j] <- ifelse(settled, out[, max(j - 1L, 1L)], ifelse(now, d[, j], 0))
    settled <- settled | now
  }
  out
}



# Which ends of each timespan are unbounded: a bound with no date or time
# field, one whose year is unknown, which can be any year at all, or an end
# marked open, which `as.timespan()` gives a value whose year is unknown.
open_ends <- function(x) {
  arr <- vctrs::field(x, "tmspn_arr")
  list(
    below = bound_empty(arr, "lb") | is.na(arr[, "year", "lb"]),
    above = bound_empty(arr, "ub") | is.na(arr[, "year", "ub"]) |
      vctrs::field(x, "tmspn_open_end")
  )
}

# whether each bound of a timespan array has no date or time field
bound_empty <- function(arr, bound) {
  dt <- !dimnames(arr)[[2]] %in% c("tzhour", "inclusive")
  rowSums(!is.na(arr[, dt, bound, drop = FALSE])) == 0
}

# The signs of `e1 - e2` at each resolution, as the least and the greatest
# they can be (see compare_timespans()), for timespans not yet completed.  The
# bounds are completed to compare them, and an unbounded end then decides the
# side it is on: a start that can be as early as any time can make `e1 - e2`
# negative at every resolution, and an end that can be as late as any time
# positive, whatever the completed bounds say.
compare_spans <- function(e1, e2) {
  open1 <- open_ends(e1)
  open2 <- open_ends(e2)
  signs <- compare_gmt_timespans(complete_timespan(e1), complete_timespan(e2))
  signs$least[open1$below | open2$above, ] <- -1
  signs$greatest[open1$above | open2$below, ] <- 1
  signs
}

gt_lt_gte_lte_timespans <- function(generic, e1, e2) {
  na <- ifelse(is.na(e1) | is.na(e2), NA_integer_, 0)

  # build comparison matrices
  x <- compare_spans(e1, e2)

  # apply comparison, which is settled where both extremes answer alike
  least <- do.call(generic, list(cbind(na, x$least), 0))
  greatest <- do.call(generic, list(cbind(na, x$greatest), 0))
  parttime_logical(ifelse(least == greatest, least, NA))
}



# `==` and `!=` between timespans, at each resolution: two timespans are
# equal when their starts are and their ends are (see eq_timespan_matrix()).
eq_neq_timespans <- function(generic, e1, e2) {
  x <- eq_timespan_matrix(e1, e2)
  if (identical(generic, "!=")) x <- !x
  parttime_logical(cbind(na = is.na(e1) | is.na(e2), x))
}

# Whether two timespans denote the same interval, at each resolution from
# year to second.  Each bound is compared as completed for a comparison, at
# the earliest and the latest that an unknown UTC offset (-12:00 to +14:00)
# allows.  Before the last column a start is compared by its time and an end
# by the last time in the timespan, truncated to the field of the column, as
# `<` compares them; the last column compares the bounds themselves, and an
# end that one timespan includes and the other excludes is not the same end.
# An open bound equals only another open bound; a bound whose year is unknown
# is undecided against any bound that is not open, unless a field that both
# know, at the same known offset, differs.
eq_timespan_matrix <- function(e1, e2) {
  b1 <- span_bounds(e1)
  b2 <- span_bounds(e2)
  start <- bound_equal(b1$lb, b2$lb)
  end <- bound_equal(b1$ub, b2$ub)
  out <- start & end
  colnames(out) <- b1$fields
  out
}

# The bounds of each timespan, read for eq_timespan_matrix(): for each of
# `lb` and `ub`, whether it is open or has an unknown year, its earliest and
# latest time in UTC (`lo`, `hi`), the same for the time a coarser field reads
# (`coarse_lo`, `coarse_hi`: the start, or the last time in the timespan), its
# inclusivity, and its fields as recorded.
span_bounds <- function(x) {
  fields <- setdiff(datetime_parts, "tzhour")
  arr <- vctrs::field(x, "tmspn_arr")
  tz_na <- cbind(lb = is.na(arr[, "tzhour", "lb"]), ub = is.na(arr[, "tzhour", "ub"]))

  # completed with every unknown offset at its earliest (+14:00) and at its
  # latest (-12:00).  The last time of a timespan, max(end - 1us, start), is
  # earliest when both bounds are and latest when both are.
  early <- complete_timespan(x)
  vctrs::field(early, "tmspn_arr")[tz_na[, "ub"], "tzhour", "ub"] <- 14
  late <- early
  vctrs::field(late, "tmspn_arr")[tz_na[, "lb"], "tzhour", "lb"] <- -12
  vctrs::field(late, "tmspn_arr")[tz_na[, "ub"], "tzhour", "ub"] <- -12
  inclusive <- vctrs::field(early, "tmspn_arr")[, "inclusive", , drop = FALSE] == 1

  lb_lo <- bound_utc(early, "lb", fields)
  lb_hi <- bound_utc(late, "lb", fields)
  list(
    fields = fields,
    lb = c(
      bound_kind(x, "lb"),
      list(
        lo = lb_lo, hi = lb_hi, coarse_lo = lb_lo, coarse_hi = lb_hi,
        inclusive = inclusive[, 1L, 1L]
      )
    ),
    ub = c(
      bound_kind(x, "ub"),
      # an end before the start, of an empty timespan, is read at the start,
      # as latest_in_span() reads it
      list(
        lo = later_of(bound_utc(early, "ub"), bound_utc(early, "lb"))[, fields, drop = FALSE],
        hi = later_of(bound_utc(late, "ub"), bound_utc(late, "lb"))[, fields, drop = FALSE],
        coarse_lo = latest_in_span(early)[, fields, drop = FALSE],
        coarse_hi = latest_in_span(late)[, fields, drop = FALSE],
        inclusive = inclusive[, 1L, 2L]
      )
    )
  )
}

# The bound `bound` of each completed timespan in `span`, in UTC
bound_utc <- function(span, bound, fields = datetime_parts) {
  arr <- vctrs::field(span, "tmspn_arr")
  to_gmt(extract(arr, , datetime_parts, bound, drop = 3))[, fields, drop = FALSE]
}

# What kind of bound `bound` of each timespan is: open, or of an unknown year
# (open_ends() counts both unbounded), with its fields as recorded and whether
# its offset is known
bound_kind <- function(x, bound) {
  arr <- vctrs::field(x, "tmspn_arr")
  open <- bound_empty(arr, bound)
  unbounded <- open_ends(x)[[if (bound == "lb") "below" else "above"]]
  recorded <- extract(arr, , datetime_parts, bound, drop = 3)
  list(
    open = open,
    unknown_year = !open & unbounded,
    recorded = recorded,
    tz_known = !is.na(recorded[, "tzhour"])
  )
}

# Whether bounds `a` and `b` (from span_bounds()) are the same, at each
# resolution: TRUE, FALSE or NA where it is undecided
bound_equal <- function(a, b) {
  out <- between_equal(a$coarse_lo, a$coarse_hi, b$coarse_lo, b$coarse_hi)
  last <- ncol(out)
  exact <- between_equal(a$lo, a$hi, b$lo, b$hi)[, last]
  exact[a$inclusive != b$inclusive] <- FALSE
  out[, last] <- exact

  # a field known to both bounds of unknown year, at one known offset
  fields <- colnames(out)
  same_tz <- a$tz_known & b$tz_known &
    a$recorded[, "tzhour"] == b$recorded[, "tzhour"]
  differ <- !is.na(a$recorded[, fields, drop = FALSE]) &
    !is.na(b$recorded[, fields, drop = FALSE]) &
    a$recorded[, fields, drop = FALSE] != b$recorded[, fields, drop = FALSE]
  differ[, "year"] <- FALSE
  differ <- row_cumsum(differ * 1) > 0 & same_tz

  unknown <- a$unknown_year | b$unknown_year
  out[unknown, ] <- ifelse(differ[unknown, , drop = FALSE], FALSE, NA)

  either_open <- a$open | b$open
  out[either_open, ] <- a$open[either_open] & b$open[either_open]
  out
}

# Whether two times known only to lie in [lo1, hi1] and [lo2, hi2] are the same
# when truncated to each column: TRUE where all four agree, FALSE where the
# ranges do not meet, NA otherwise
between_equal <- function(lo1, hi1, lo2, hi2) {
  above <- truncated_signs(lo1, hi2)
  below <- truncated_signs(hi1, lo2)
  out <- ifelse(above == 0 & below == 0, TRUE, NA)
  out[above > 0 | below < 0] <- FALSE
  out
}



#' Equality of partial_time objects at each resolution
#'
#' Down to a given field, two values are equal while every field so far is
#' known to both and the same, and unequal once a field known to both differs,
#' whatever is unknown before it: the 13th of April of an unknown year is not
#' the 14th of April 2015.  An unknown offset leaves uncertain every known
#' field that a shift of -12 to +14 hours can change.
#'
#' The final column compares the values as the times they can denote.  They are
#' equal when each denotes one time and the two coincide.  They are unequal when
#' one ends before the other begins, or when they share an offset and a field
#' known to both differs.  No other pair is searched for a time in common, so
#' values at different or unknown offsets that interleave are left uncertain.
#'
#' @param e1 objects
#' @param e2 objects
#'
#' @return a logical matrix with a row for each element and a column for each
#'   field
#' @noRd
eq_parttime_matrix <- function(e1, e2) {
  e1_mat <- vctrs::field(e1, "pttm_mat")
  e2_mat <- vctrs::field(e2, "pttm_mat")
  tz <- colnames(e1_mat) == "tzhour"

  x <- uncertain_offset_fields(e1) == uncertain_offset_fields(e2)
  differ <- !is.na(x) & !x
  equal <- !is.na(x) & x
  for (i in which(!tz)[-1]) {
    differ[, i] <- differ[, i] | differ[, i - 1]
    equal[, i] <- equal[, i] & equal[, i - 1]
  }

  x[] <- NA
  x[equal] <- TRUE
  x[differ] <- FALSE

  # at full resolution: one time each and the same one, or none in common
  signs <- compare_spans(as.timespan(e1), as.timespan(e2))
  least <- signs$least[, ncol(signs$least)]
  greatest <- signs$greatest[, ncol(signs$greatest)]
  same_tz <- e1_mat[, tz] == e2_mat[, tz]

  x[, tz] <- ifelse(least == 0 & greatest == 0, TRUE, NA)
  x[which(least > 0 | greatest < 0), tz] <- FALSE
  x[which(same_tz & differ[, max(which(!tz))]), tz] <- FALSE
  x
}



# The field matrix of `x` with every known field that an unknown offset leaves
# uncertain set to NA.  The offset can be anything from -12:00 to +14:00, so a
# value with no offset lies anywhere from its earliest time 14 hours back to
# its latest 12 hours on.  A known field is uncertain where those two times
# differ in it, or in a known field above it: "2019-06-15" can be the 14th to
# the 16th in UTC but is in June, and "2019-01-01" can be in 2018 or 2019.
uncertain_offset_fields <- function(x) {
  m <- vctrs::field(x, "pttm_mat")
  dt <- colnames(m) != "tzhour"
  rows <- which(is.na(m[, "tzhour"]) & rowSums(!is.na(m[, dt, drop = FALSE])) > 0)
  if (!length(rows)) return(m)

  arr <- vctrs::field(complete_timespan(as.timespan(x[rows])), "tmspn_arr")
  earliest <- to_gmt(extract(arr, , datetime_parts, "lb", drop = 3))
  latest <- extract(arr, , datetime_parts, "ub", drop = 3)
  # an exclusive end is the first time after the value; step back off it
  exclusive <- arr[, "inclusive", "ub"] == 0
  latest[exclusive, "sec"] <- latest[exclusive, "sec"] - 1e-6
  latest <- to_gmt(latest)

  fields <- colnames(m)[dt]
  known <- !is.na(m[rows, fields, drop = FALSE])
  differ <- known & earliest[, fields, drop = FALSE] != latest[, fields, drop = FALSE]
  # a field below an uncertain one is uncertain too
  uncertain <- t(apply(differ, 1, cumsum)) > 0
  if (length(fields) == 1L) uncertain <- t(uncertain)
  sub <- m[rows, fields, drop = FALSE]
  sub[uncertain] <- NA
  m[rows, fields] <- sub
  m
}



#' Not-equal comparison handler for partial_time objects
#'
#' @param generic the generic operator selected
#' @param e1 objects
#' @param e2 objects
#'
#' @examples
#' x <- as.parttime(c("2019", "2018-01",    NA, "2011"))
#' y <- as.parttime(c("2019", "2018-01-03", NA, "2010-01"))
#'
#' x != y
#'
#' @keywords internal
#'
neq_parttimes <- function(generic, e1, e2) {
  na <- is.na(e1) | is.na(e2)
  parttime_logical(cbind(na, !eq_parttime_matrix(e1, e2)))
}



#' Equal comparison handler for partial_time objects
#'
#' @param generic the generic operator selected
#' @param e1 objects
#' @param e2 objects
#'
#' @examples
#' x <- as.parttime(c("2019", "2018-01-04", NA, "2011"))
#' y <- as.parttime(c("2019", "2018-01-03", NA, "2010-01"))
#'
#' x == y
#'
#' @keywords internal
#'
eq_parttimes <- function(generic, e1, e2) {
  na <- is.na(e1) | is.na(e2)
  parttime_logical(cbind(na, eq_parttime_matrix(e1, e2)))
}



comparison_generics <- c("==", "!=", "<", "<=", ">", ">=")



#' Read a comparison operand as a partial_time
#'
#' @param x a value on either side of a comparison
#'
#' @return `x` as a `partial_time`, or `NULL` when its type has no reading as
#'   one. A bare `NA` is the missing value of any type.
#' @noRd
comparable_parttime <- function(x) {
  castable <- is.partial_time(x) ||
    inherits(x, c("Date", "POSIXt")) ||
    is.character(x) ||
    (is.logical(x) && !is.object(x) && all(is.na(x)))

  if (castable) as.parttime(x) else NULL
}



#' Stop for an operation that the classes of its operands do not define
#'
#' @param generic the name of the operation
#' @param e1,e2 the operands; `e2` is missing for a unary operator
#' @noRd
stop_undefined_op <- function(generic, e1, e2) {
  msg <- if (missing(e2)) {
    sprintf("unary '%s' is not defined for \"%s\" objects", generic, class(e1)[1])
  } else {
    sprintf(
      "'%s' is not defined for \"%s\" and \"%s\" objects",
      generic, class(e1)[1], class(e2)[1]
    )
  }
  stop(errorCondition(msg, class = c("parttime_undefined_op", "parttime_error")))
}



#' Use the partial_time operators when the other side has operators of its own
#'
#' With a `Date` or a `POSIXct` on the other side, R finds two different
#' methods for one operator and uses neither, unless a class claims the pair
#' through [base::chooseOpsMethod()]. `Ops.partial_time()` reads the other side
#' or stops with an error that names its class, and `Ops.timespan()` stops
#' likewise for anything but a timespan.
#'
#' @inheritParams base::chooseOpsMethod
#' @return `TRUE`
#' @noRd
#' @export
chooseOpsMethod.partial_time <- function(x, y, mx, my, cl, reverse) {
  TRUE
}

#' @export
chooseOpsMethod.timespan <- chooseOpsMethod.partial_time



#' Handler for Ops generics for partial_time objects
#'
#' @param e1 objects
#' @param e2 objects
#'
#' @details
#' Only the six comparison operators are defined. `==` and `!=` compare the
#' fields of the two values; for `<`, `<=`, `>` and `>=` the values are first
#' converted to timespans. Every other operator, such as `-`, `+` with a number
#' or a unary `-`, stops with an error that names the operator and the classes
#' of its operands, and so does [diff()], which subtracts. Adding a lubridate
#' `Period` has a method of its own.
#'
#' `<`, `<=`, `>` and `>=` answer for every time the two values can denote: an
#' unknown field can be anything in its range, an unknown year any year at all,
#' and an unknown offset anything from -12:00 to +14:00. The answer is `TRUE`
#' when the relation holds for every such pair of times, `FALSE` when it holds
#' for none, and `NA` otherwise.  The result also answers at each field, for
#' [definitely()] and [possibly()] with `by`: there the two values are
#' compared truncated to that field, so `"2019-05" < "2019-06"` is `FALSE` by
#' year and `TRUE` by month.  An open end of a timespan likewise reaches
#' before or after any time, so March of an unknown year is neither before
#' year -1 nor after 10001, and `timespan(NA, "2015")` is neither before nor
#' after -0044.
#'
#' `==` is `TRUE` only for two values that each denote one time, and the same
#' one. It is `FALSE` when one value ends before the other begins, or when both
#' are recorded at the same offset and a field known to both differs. In every
#' other case it is `NA`; that includes two values at different or unknown
#' offsets whose times interleave without ever coinciding. `!=` is the negation
#' of `==`.
#'
#' A `Date`, a `POSIXct` or `POSIXlt`, or a character vector on either side of
#' a comparison is read with [as.parttime()] first. A `Date` therefore compares
#' as a day whose time of day is unknown, at the assumed UTC offset, and a
#' date-time as the one time it is, at its own UTC offset. A value of any other
#' type is an error.
#'
#' A bare `NA`, which is logical, compares as a missing value, so `x == NA` is
#' `NA` for every element. A missing number is still a number: `x == NA_real_`
#' and `x == NA_integer_` stop with the error that the operator is not defined
#' for a `partial_time` and a number, as `x == 1` does.
#'
#' The two sides are recycled to a common length by the rules of
#' [vctrs::vec_recycle_common()]: a side of length one is repeated, and any
#' other pair of unequal lengths is an error.
#'
#' @return the binary operator result of `partial_time` `e1` with `e2`. See
#'   Details for more information on operator behaviors.
#'
#' @examples
#' #                 when assume_tz "GMT"         when assume_tz NA
#' #                 ---------------------------  ---------------------------
#' #                 raw    possibly  definitely  raw   possibly  definitely
#' #                 -----  --------- ----------  ----- --------- -----------
#' #     1998 < 1999 TRUE   TRUE      TRUE        NA    TRUE      FALSE
#' #     1998 < 1997 FALSE  FALSE     FALSE       NA    TRUE      FALSE
#' #     1999 < 1999 NA     TRUE      FALSE       NA    TRUE      FALSE
#' # 1998 < 1999/1/3 TRUE   TRUE      TRUE        TRUE  TRUE      TRUE
#'
#' parttime(1998) < parttime(1999)
#' parttime(1998) < parttime(1997)
#' parttime(1999) < parttime(1999)
#' parttime(1998) < parttime(1999, 1, 3)
#'
#' @seealso possibly definitely
#' @export
Ops.partial_time <- function(e1, e2) {
  if (missing(e2)) stop_undefined_op(.Generic, e1)
  if (!.Generic %in% comparison_generics) stop_undefined_op(.Generic, e1, e2)

  x1 <- comparable_parttime(e1)
  x2 <- comparable_parttime(e2)
  if (is.null(x1) || is.null(x2)) stop_undefined_op(.Generic, e1, e2)

  operands <- vctrs::vec_recycle_common(e1 = x1, e2 = x2)
  e1 <- operands$e1
  e2 <- operands$e2

  f <- switch(
    .Generic,
    "==" = eq_parttimes,
    "!=" = neq_parttimes,
    NULL
  )

  if (!is.null(f)) {
    return(missing_parttime_logical(f(.Generic, e1, e2), is.na(e1) | is.na(e2)))
  }

  do.call(.Generic, list(as.timespan(e1), as.timespan(e2)))
}



#' Handler for Ops generics for timespan objects
#'
#' @param e1 objects
#' @param e2 objects
#'
#' @details
#' The six comparison operators are defined, and only between two timespans:
#' `==` and `!=`, like `<`, refuse a `partial_time`, text, a `Date`, a
#' date-time, a bare `NA` or a number on either side.  The two timespans are
#' recycled to a common length by the rules of
#' [vctrs::vec_recycle_common()]. Every other operator, and every other type on
#' the other side, stops with an error of class `parttime_undefined_op` that
#' names the operator and the classes of its operands.
#'
#' `<`, `<=`, `>` and `>=` say whether one timespan lies before the other, as
#' described for [Ops.partial_time()].
#'
#' `==` says whether two timespans are the same interval: the same start and
#' the same end, each included or excluded alike.  `timespan("2019", "2020")`
#' is `==` to `as.timespan("2019")` and to `timespan("2019-01-01T00:00:00",
#' "2020-01-01T00:00:00")`, and not to `timespan("2019", "2020", c(TRUE,
#' TRUE))`, which runs to the end of 2020.  A bound with an unknown UTC offset
#' can be anywhere from -12:00 to +14:00, so `==` is `NA` where the offset
#' decides it.  An open end is the same as another open end on the same side
#' and as no bound that is not open.  A bound whose year is unknown can be in
#' any year: `==` is `NA` against a bound that is not open, and `FALSE` only
#' where a field that both bounds know, at the same known offset, differs.  A
#' missing timespan gives `NA`.  `!=` is the negation of `==`.
#'
#' At a field resolution, for [definitely()] and [possibly()] with `by`, `==`
#' compares each start, and the last time of each timespan, truncated to that
#' field, as `<` does: `timespan("2019-01-01T05:00:00", "2020")` is `==` to
#' `as.timespan("2019")` by day but not by hour.
#'
#' `==` compares the intervals the timespans denote; [duplicated()],
#' [unique()], [match()] and `%in%` compare the records (see
#' \link{timespan_identity}).
#'
#' Timespans have no order, so [sort()], [order()], [rank()], [min()] and
#' [max()] are errors (see \link{timespan_order}).
#'
#' @return the binary operator result of `timespan` `e1` with `e2`, a
#'   logical vector that [definitely()] and [possibly()] also read at each
#'   field.  See Details for more information on operator behaviors.
#'
#' @examples
#' x <- as.timespan("2019")
#' x == timespan("2019-01-01T00:00:00", "2020-01-01T00:00:00")
#' x == timespan("2019", "2020", c(TRUE, TRUE))
#' definitely(timespan("2019-01-01T05:00:00", "2020") == x, by = "day")
#'
#'
#' @export
Ops.timespan <- function(e1, e2) {
  # rank() and is.unsorted() order an object by comparing its elements in
  # base's `.gt()` and `.gtn()`, which need a total order
  caller <- sys.function(sys.parent())
  if (identical(caller, get(".gt", envir = baseenv()))) {
    stop_timespan_unordered("rank")
  }
  if (identical(caller, get(".gtn", envir = baseenv()))) {
    stop_timespan_unordered("is.unsorted")
  }

  f <- switch(
    .Generic,
    ">"  = gt_lt_gte_lte_timespans,
    "<"  = gt_lt_gte_lte_timespans,
    ">=" = gt_lt_gte_lte_timespans,
    "<=" = gt_lt_gte_lte_timespans,
    "==" = eq_neq_timespans,
    "!=" = eq_neq_timespans,
    NULL
  )

  if (missing(e2)) stop_undefined_op(.Generic, e1)
  if (is.null(f) || !is_timespan(e1) || !is_timespan(e2)) {
    stop_undefined_op(.Generic, e1, e2)
  }

  operands <- vctrs::vec_recycle_common(e1 = e1, e2 = e2)
  e1 <- operands$e1
  e2 <- operands$e2

  # Missingness and open ends are read before the bounds are completed, which
  # fills every component and leaves nothing to tell either by.
  na <- is.na(e1) | is.na(e2)
  missing_parttime_logical(f(.Generic, e1, e2), na)
}
