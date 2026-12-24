#' Determine whether one object includes another
#'
#' `e1` includes `e2` when every time that `e2` can denote is a time that `e1`
#' can denote. A missing value can denote any time, so it includes everything
#' and is included only in another missing value.
#'
#' The two arguments are recycled to a common length by the rules of
#' [vctrs::vec_recycle_common()].
#'
#' @param e1 object to test whether includes \code{e2}, a `partial_time` or a
#'   `timespan`
#' @param e2 object to test whether included in \code{e1}. A `Date`, a
#'   `POSIXct` or `POSIXlt` and a character vector are read with
#'   [as.parttime()] first.
#'
#' @return A logical vector indicating whether `e1` includes `e2`
#'
#' @examples
#' x <- as.parttime(c("2019", "2019-03-01"))
#'
#' includes(x, as.parttime("2019-03"))
#' includes(x, "2019-03")
#' includes(x, as.Date("2019-03-01"))
#'
#' includes(timespan("2019-03", "2019-06"), c("2019-04-15", "2019-06-01"))
#'
#' @export
includes <- function(e1, e2) {
  UseMethod("includes")
}



#' Read the second argument of `includes()` as a partial_time
#'
#' @inheritParams includes
#' @return `e2` as a `partial_time`; an error that names both classes when it
#'   has no reading as one.
#' @noRd
included_parttime <- function(e1, e2) {
  e2_pttm <- comparable_parttime(e2)
  if (is.null(e2_pttm)) stop_undefined_op("includes", e1, e2)
  e2_pttm
}



#' Determine whether a partial time contains an object
#'
#' @inheritParams includes
#' @inherit includes return
#'
#' @method includes partial_time
#' @export
includes.partial_time <- function(e1, e2) {
  UseMethod("includes.partial_time", e2)
}



#' Test for whether a timestamp could be included within parttime uncertainty
#'
#' `e1` includes `e2` when every field that `e1` knows is known to `e2` and is
#' the same. The UTC offset is one of those fields, so two values recorded at
#' different offsets do not include one another, whichever times they denote.
#'
#' @inheritParams includes
#'
#' @return A logical vector indicating whether `partial_time` `e1` includes
#'   `partial_time` `e2`
#'
#' @examples
#' x_chr <- c("2019", "2019-03-01", "2019-03",    "2018",    "",     "2018", "")
#' y_chr <- c("2019", "2019-03",    "2019-03-01", "2016-05", "2018", "",     "")
#'
#' x <- as.parttime(x_chr)
#' y <- as.parttime(y_chr)
#'
#' includes(x, y)
#'
#' @method includes.partial_time partial_time
#' @export
includes.partial_time.partial_time <- function(e1, e2) {
  es <- vctrs::vec_recycle_common(e1 = e1, e2 = e2)
  e1f <- vctrs::field(es$e1, "pttm_mat")
  e2f <- vctrs::field(es$e2, "pttm_mat")
  unname(!apply(e1f != e2f | (!is.na(e1f) & is.na(e2f)), 1, any, na.rm = TRUE))
}



#' Test whether a partial time includes a value that reads as a partial time
#'
#' @inheritParams includes
#' @inherit includes return
#'
#' @method includes.partial_time default
#' @export
includes.partial_time.default <- function(e1, e2) {
  includes.partial_time.partial_time(e1, included_parttime(e1, e2))
}



#' Determine whether a timespan contains an object
#'
#' @inheritParams includes
#' @inherit includes return
#'
#' @method includes timespan
#' @export
includes.timespan <- function(e1, e2) {
  UseMethod("includes.timespan", e2)
}



#' Whether a bound of each timespan has no known date or time field
#'
#' @param x a timespan
#' @param bound `"lb"` or `"ub"`
#' @return A logical vector with an element for each timespan.
#' @noRd
unbounded <- function(x, bound) {
  arr <- vctrs::field(x, "tmspn_arr")
  dt <- !dimnames(arr)[[2]] %in% c("tzhour", "inclusive")
  rowSums(!is.na(arr[, dt, bound, drop = FALSE])) == 0
}



#' Test whether one timespan lies within another
#'
#' `e1` includes `e2` when `e2` starts no earlier and ends no later than `e1`,
#' with every unknown field and unknown UTC offset of a bound taken at the value
#' that makes its timespan widest. A bound that `e1` excludes and `e2` includes
#' must lie strictly inside `e1`. A bound with no known field is open-ended: it
#' includes any bound, and is included only by another such bound.
#'
#' @inheritParams includes
#' @inherit includes return
#'
#' @method includes.timespan timespan
#' @export
includes.timespan.timespan <- function(e1, e2) {
  es <- vctrs::vec_recycle_common(e1 = e1, e2 = e2)

  # read before the bounds are completed, which leaves no field unknown
  e1_no_start <- unbounded(es$e1, "lb")
  e1_no_end <- unbounded(es$e1, "ub")
  e2_no_start <- unbounded(es$e2, "lb")
  e2_no_end <- unbounded(es$e2, "ub")

  e1 <- complete_timespan(es$e1)
  e2 <- complete_timespan(es$e2)

  e1_inc <- extract(vctrs::field(e1, "tmspn_arr"), , "inclusive", , drop = 2) == 1
  e2_inc <- extract(vctrs::field(e2, "tmspn_arr"), , "inclusive", , drop = 2) == 1

  # the completed bounds are single times, so each comparison is settled
  starts_inside <- ifelse(
    !e1_inc[, "lb"] & e2_inc[, "lb"],
    as.logical(start.timespan(e1) < start.timespan(e2)),
    as.logical(start.timespan(e1) <= start.timespan(e2))
  )
  ends_inside <- ifelse(
    !e1_inc[, "ub"] & e2_inc[, "ub"],
    as.logical(end.timespan(e2) < end.timespan(e1)),
    as.logical(end.timespan(e2) <= end.timespan(e1))
  )

  unname(
    (e1_no_start | (!e2_no_start & starts_inside)) &
      (e1_no_end | (!e2_no_end & ends_inside))
  )
}



#' Test whether a timespan includes a value that reads as a partial time
#'
#' The value is included when every time it can denote lies within the
#' timespan.
#'
#' @inheritParams includes
#' @inherit includes return
#'
#' @method includes.timespan default
#' @export
includes.timespan.default <- function(e1, e2) {
  includes.timespan.timespan(e1, as.timespan(included_parttime(e1, e2)))
}
