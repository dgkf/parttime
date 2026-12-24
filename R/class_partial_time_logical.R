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



# The column of the comparison matrix that `res` names: one column name, or
# one whole-number column index.
validate_res <- function(x, res) {
  cols <- colnames(attr(x, "pttm_lgl"))
  if (is.character(res) && length(res) == 1L)
    res <- match(res, cols)

  if (!is.numeric(res) || length(res) != 1L || !is.finite(res) ||
      res %% 1 != 0 || res < 1 || res > length(cols)) {
    stop(errorCondition(
      paste0(
        "The resolution must be one of ", spoken_list(cols, quote = TRUE),
        ", or a whole number from 1 to ", length(cols), "."
      ),
      class = c("parttime_invalid_argument", "parttime_error")
    ))
  }

  res
}



#' @export
as.logical.partial_time_logical <- function(x, ...,
    res = ncol(attr(x, "pttm_lgl"))) {
  res <- validate_res(x, res)
  unname(attr(x, "pttm_lgl")[, res])
}



#' Subset a partial time comparison
#'
#' Keeps the class and the answers at every resolution of the elements
#' selected, so that [possibly()] and [definitely()] still apply to the
#' result. An index beyond the end selects a comparison that is `NA`
#' throughout, as it selects `NA` from a logical vector.
#'
#' A comparison cannot be assigned into: `cmp[i] <- value` and
#' `cmp[[i]] <- value` stop with an error, because one logical value does not
#' say what the answer is at every resolution. Convert the comparison with
#' [possibly()], [definitely()] or [as.logical()] first and assign into that.
#' [ifelse()] assigns into its test, so it needs the converted comparison too.
#'
#' @param x a `partial_time_logical`, the result of comparing partial times
#' @param i the elements to select: positive or negative positions, or a
#'   logical vector. All elements when missing.
#' @param ... the elements an assignment names
#' @param value the value an assignment gives
#'
#' @return A `partial_time_logical` of the selected comparisons. The
#'   assignment forms do not return.
#'
#' @examples
#' cmp <- as.parttime(c("2019", "2020", "2021")) < as.parttime("2020-06")
#' cmp[2:3]
#' possibly(cmp[2:3])
#' definitely(cmp[-1])
#'
#' # settle the comparison, then assign
#' settled <- possibly(cmp)
#' settled[2] <- FALSE
#' settled
#'
#' @export
`[.partial_time_logical` <- function(x, i) {
  if (missing(i)) return(x)

  # positions, so that the rows are chosen as the elements of a vector are
  rows <- seq_along(x)[i]
  parttime_logical(attr(x, "pttm_lgl")[rows, , drop = FALSE])
}

#' @rdname sub-.partial_time_logical
#' @export
`[<-.partial_time_logical` <- function(x, ..., value) {
  stop(
    "A partial time comparison cannot be assigned into, because one value ",
    "does not give its answer at every resolution. Convert it with ",
    "`possibly()`, `definitely()` or `as.logical()` first.",
    call. = FALSE
  )
}

#' @rdname sub-.partial_time_logical
#' @export
`[[<-.partial_time_logical` <- `[<-.partial_time_logical`



#' @export
print.partial_time_logical <- function(x, ...) {
  print(as.logical(x))
}



#' @export
format.partial_time_logical <- function(x, ...) {
  format(as.logical(x))
}
