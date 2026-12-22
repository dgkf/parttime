#' Retrieve the start or end of a timespan
#'
#' Methods for [stats::start()] and [stats::end()] on `timespan` objects,
#' returning the lower or upper bound as a `partial_time`.
#'
#' @param x A `timespan` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return The starting or ending `partial_time` of a `timespan` object.
#'
#' @importFrom utils head
#' @name start.timespan
#' @exportS3Method stats::start
start.timespan <- function(x, ...) {
  cols <- utils::head(dimnames(vctrs::field(x, "tmspn_arr"))[[2]], -1L)
  dns <- dimnames(vctrs::field(x, "tmspn_arr"))
  # the fields of a bound are carried as they are; a matrix cast would refuse
  # an offset outside -12:00 to +14:00, which a bound made from a POSIXct in
  # local mean time can hold
  new_partial_time(array(
    vctrs::field(x, "tmspn_arr")[, cols, "lb"],
    dim = c(length(x), length(cols)),
    dimnames = list(dns[[1L]], cols)
  ))
}

#' @rdname start.timespan
#' @importFrom utils head
#' @exportS3Method stats::end
end.timespan <- function(x, ...) {
  cols <- utils::head(dimnames(vctrs::field(x, "tmspn_arr"))[[2]], -1L)
  dns <- dimnames(vctrs::field(x, "tmspn_arr"))
  # carried unchecked, as in `start.timespan()`
  new_partial_time(array(
    vctrs::field(x, "tmspn_arr")[, cols, "ub"],
    dim = c(length(x), length(cols)),
    dimnames = list(dns[[1L]], cols)
  ))
}



#' Timespans have no order
#'
#' Two timespans can overlap, or one can hold the other, so there is no one
#' order to sort them in.  [sort()], [order()], [xtfrm()], [rank()], [min()],
#' [max()] and [range()] of a `timespan` vector are errors of class
#' `parttime_timespan_unsupported`, and so is [vctrs::vec_compare()].  Sort by
#' [start()] or [end()], or compare timespans with `<` and the other
#' operators, which say for each pair whether one is before the other.
#'
#' vctrs and dplyr need an order of the records themselves to find equal ones,
#' and `vec_proxy_order()` gives one: by the fields of the start as recorded,
#' year first, then those of the end, then whether the end is open, with an
#' unknown field last.  It is what lets a join on a timespan column work, and
#' [vctrs::vec_sort()], [vctrs::vec_order()] and `dplyr::arrange()` use it too.
#' It orders records, not intervals: the start `"2019-06"` comes before
#' `"2019-06-01T00:00"`, which is the same time, and an unknown offset or year
#' is not resolved.
#'
#' @param x A `timespan` vector.
#' @param ... Not used.
#' @param na.rm Not used.
#' @return For `vec_proxy_order()`, a data frame with a row for each timespan;
#'   every other method stops with an error.
#'
#' @examples
#' x <- c(as.timespan("2019"), as.timespan("2018"))
#' try(sort(x))
#' x[order(start(x))]
#'
#' # the order of the records, which joins use
#' vctrs::vec_sort(x)
#'
#' @name timespan_order
NULL

#' @rdname timespan_order
#' @export
xtfrm.timespan <- function(x) {
  stop_timespan_unordered("xtfrm")
}

#' @rdname timespan_order
#' @importFrom vctrs vec_proxy_compare
#' @export
vec_proxy_compare.timespan <- function(x, ...) {
  stop_timespan_unordered("vec_proxy_compare")
}

#' @rdname timespan_order
#' @importFrom vctrs vec_proxy_order
#' @export
vec_proxy_order.timespan <- function(x, ...) {
  arr <- vctrs::field(x, "tmspn_arr")
  values <- matrix(arr, nrow = dim(arr)[[1L]])
  colnames(values) <- paste(
    rep(dimnames(arr)[[2L]], times = 2L),
    rep(dimnames(arr)[[3L]], each = dim(arr)[[2L]]),
    sep = "_"
  )
  out <- as.data.frame(values)
  out$open_end <- vctrs::field(x, "tmspn_open_end")
  # a missing timespan is missing in every column, as vctrs reads missingness
  out$open_end[is.na(x)] <- NA
  out
}

#' @rdname timespan_order
#' @export
min.timespan <- function(x, ..., na.rm = FALSE) {
  stop_timespan_unordered("min")
}

#' @rdname timespan_order
#' @export
max.timespan <- function(x, ..., na.rm = FALSE) {
  stop_timespan_unordered("max")
}

#' @rdname timespan_order
#' @export
range.timespan <- function(x, ..., na.rm = FALSE) {
  stop_timespan_unordered("range")
}

stop_timespan_unordered <- function(fn) {
  stop(errorCondition(
    paste0(
      "`", fn, "()` cannot order timespans, which can overlap; order them by ",
      "`start()` or `end()`."
    ),
    class = c("parttime_timespan_unsupported", "parttime_error")
  ))
}
