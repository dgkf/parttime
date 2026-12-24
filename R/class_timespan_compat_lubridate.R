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



# A timespan has no single field to replace.  Without these methods the
# replacement generics extended from lubridate's reach lubridate's own methods,
# which fail with a vctrs cast error.
for (setter in c("year<-", "month<-", "day<-", "hour<-", "minute<-", "second<-")) {
  methods::setMethod(
    setter,
    methods::signature("timespan"),
    eval(bquote(function(x, value) stop_timespan_unsupported(.(setter))))
  )
}
rm(setter)
