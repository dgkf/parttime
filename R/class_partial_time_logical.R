#' This class is purely for retaining logical information for immediate
#' truncation as to not overccomplicate coersion needs with another vctr class
#'
#' @param x create a parttime logical to store logical matrix following parttime
#'   comparison operations
#'
#' @keywords internal
#'
parttime_logical <- function(x) {
  structure(unname(x[, ncol(x)]),
    pttm_lgl = x,
    class = c("partial_time_logical", "logical"))
}



#' Leave a comparison with a missing value unanswered
#'
#' A missing value has no components to compare, so the comparison is `NA` at
#' every resolution.  `definitely()` and `possibly()` resolve an uncertain
#' comparison and leave one that is `NA` throughout as `NA`.
#'
#' @param x a partial_time_logical
#' @param na a logical vector, `TRUE` where either value compared was missing
#'
#' @return `x`, with the comparisons flagged by `na` set to `NA`
#' @noRd
missing_parttime_logical <- function(x, na) {
  lgl <- attr(x, "pttm_lgl")
  lgl[na, ] <- NA
  parttime_logical(lgl)
}



validate_res <- function(x, res) {
  if (is.character(res))
    res <- match(res, colnames(attr(x, "pttm_lgl")))

  if (!is.finite(res) || res < 1 || res > ncol(attr(x, "pttm_lgl")))
    stop("res must be a valid pttm_lgl matrix column index")

  res
}



#' @export
as.logical.partial_time_logical <- function(x, ...,
    res = ncol(attr(x, "pttm_lgl"))) {
  res <- validate_res(x, res)
  unname(attr(x, "pttm_lgl")[, res])
}



#' @export
print.partial_time_logical <- function(x, ...) {
  print(as.logical(x))
}



#' @export
format.partial_time_logical <- function(x, ...) {
  format(as.logical(x))
}
