#' Generic for coercing timestamps to GMT timezone
#'
#' Each value is rewritten as the same instant at a UTC offset of zero.
#'
#' A value whose UTC offset is unknown cannot be converted: which time it is in
#' GMT depends on the offset.  It is returned as it is, its offset still
#' unknown.
#'
#' @param x object to coerce to GMT time
#'
#' @return A time object adjusted to GMT time, in which the values that have
#'   an offset have the offset zero
#'
#' @examples
#' to_gmt(as.parttime(c("2015-04-13T23:30:00+02:00", "2015-04-13T02:30:00-05:00")))
#'
#' @export
to_gmt <- function(x) {
  UseMethod("to_gmt")
}



#' @export
to_gmt.matrix <- function(x) {
  # The offset says how far ahead of UTC the recorded time is, so reaching UTC
  # subtracts it: 23:30+02:00 is 21:30Z.  Working in whole minutes avoids
  # floating-point drift from fractional hours, and `%/%` / `%%` split the
  # offset consistently for negative values (-345 minutes gives -6 hours and
  # 15 minutes).
  #
  # A row with no offset is not moved, and is kept out of the reflow so that
  # every field of it comes back as it was.
  known <- !is.na(x[, "tzhour"])
  gmt <- x[known, , drop = FALSE]
  off <- offset_minutes(gmt[, "tzhour"])
  gmt[, "hour"] <- gmt[, "hour"] - off %/% 60
  gmt[, "min"]  <- gmt[, "min"]  - off %% 60
  gmt[, "tzhour"] <- 0
  x[known, ] <- reflow_fields(gmt)
  x
}



#' @export
to_gmt.array <- function(x) {
  array(apply(x, 3, to_gmt), dim = dim(x), dimnames = dimnames(x))
}



#' @export
to_gmt.partial_time <- function(x) {
  vctrs::field(x, "pttm_mat") <- to_gmt(vctrs::field(x, "pttm_mat"))
  x
}



#' @export
to_gmt.timespan <- function(x) {
  vctrs::field(x, "tmspn_arr") <- to_gmt(vctrs::field(x, "tmspn_arr"))
  x
}
