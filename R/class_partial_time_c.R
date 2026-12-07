#' Concatenate partial_time objects
#'
#' A character vector among the arguments is converted with [as.parttime()],
#' which warns of text it cannot parse and gives a missing value for it.  A
#' `Date` or a `POSIXct` is converted through the common type it has with a
#' `partial_time`; see [vec_ptype2.partial_time].  Any other class is an error.
#'
#' `c()` chooses its method by its first argument alone, so this method is
#' reached only when that is a `partial_time`: `c("2020", x)` is base R's
#' concatenation of text and does not give a `partial_time`.
#'
#' Text is converted here and nowhere else.  [vctrs::vec_c()],
#' `dplyr::bind_rows()` and the other functions built on vctrs refuse to
#' combine a `partial_time` with text.
#'
#' @param ... `partial_time` objects to concatenate, character vectors, or
#'   values of a class that has a common type with a `partial_time`.  The first
#'   must be a `partial_time`.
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
  do.call(vctrs::vec_c, lapply(list(...), text_as_parttime))
}



# Text has no common type with a partial_time, so that a join or a row bind
# never reads a text column as dates.  In `c()` a partial_time comes first,
# which asks for one.
text_as_parttime <- function(x) {
  if (is.character(x)) as.parttime(x) else x
}
