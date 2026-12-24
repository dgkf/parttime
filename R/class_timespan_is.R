#' Check if elements of a timespan vector are NA
#'
#' @param x timespan vector to test
#' @param ... additional arguments unused
#'
#' @return A logical vector indicating whether each element in the
#'   `timespan` vector is `NA`.
#'
#' @export
is.na.timespan <- function(x, ...) {
  # As for a partial_time, the UTC offset says how to read a time and is filled
  # from `parttime.assume_tz_offset`, so it does not make a bound present.
  cols <- setdiff(dimnames(vctrs::field(x, "tmspn_arr"))[[2L]], c("tzhour", "inclusive"))
  unname(apply(is.na(vctrs::field(x, "tmspn_arr")[, cols, , drop = FALSE]), 1, all))
}



#' Shorthand for checking timespan inheritance
#'
#' @param x object to test
#'
#' @return A logical scalar indicating whether an object is a `timespan`
#'   object.
#'
#' @export
is_timespan <- function(x) {
  inherits(x, "timespan")
}



#' Deprecated: check for a parttime timespan
#'
#' `is.timespan()` is deprecated and will be removed in a future release: use
#' [is_timespan()].  It masks [lubridate::is.timespan()], which asks whether an
#' object is a lubridate duration, period or interval, so the answer for the
#' same object depended on which package was attached last.
#'
#' @inheritParams is_timespan
#' @return As [is_timespan()], with a warning of class
#'   `"parttime_deprecated"` (and `"deprecatedWarning"`, as
#'   [.Deprecated()] gives) on each call.
#'
#' @export
is.timespan <- function(x) {
  warning(warningCondition(
    paste0(
      "`is.timespan()` is deprecated and will be removed in a future release; ",
      "use `is_timespan()`.  It masks `lubridate::is.timespan()`, which asks ",
      "whether an object is a lubridate duration, period or interval."
    ),
    class = c("parttime_deprecated", "deprecatedWarning"),
    call = sys.call()
  ))
  is_timespan(x)
}
