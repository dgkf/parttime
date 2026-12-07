#' Concatenate partial_time objects
#'
#' A `Date`, a `POSIXct` or a character vector among the arguments is converted
#' as [as.parttime()] converts it, so the result is a `partial_time`; see
#' [vec_ptype2.partial_time].  Any other class is an error.
#'
#' `c()` chooses its method by its first argument alone, so this method is
#' reached only when that is a `partial_time`: `c("2020", x)` is base R's
#' concatenation of text and does not give a `partial_time`.
#' [vctrs::vec_c()] gives a `partial_time` in any order.
#'
#' @param ... `partial_time` objects to concatenate, or values of a class that
#'   has a common type with one.  The first must be a `partial_time`.
#'
#' @return A `partial_time` object.
#'
#' @examples
#' c(as.parttime("2015-04"), as.parttime("2016-08-01"))
#' c(as.parttime("2015-04"), "2016-08-01", as.Date("2017-01-01"))
#'
#' @export
c.partial_time <- function(...) {
  # `vctrs::vec_c()` is the concatenation the record type already defines, and
  # it is what the coercion methods in this package are written against.
  vctrs::vec_c(...)
}
