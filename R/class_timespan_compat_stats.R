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
