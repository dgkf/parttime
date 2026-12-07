#' Wrapper for lubridate as.interval
#'
#' @inheritParams lubridate::as.interval
#'
#' @return The `timespan`, unchanged
#'
#' @importFrom methods setMethod signature
#' @importFrom lubridate as.interval
#'
#' @export
methods::setMethod(
  "as.interval",
  methods::signature("timespan"),
  function(x, ...) {
    x
  }
)
