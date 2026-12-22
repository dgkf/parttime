#' Generic for coercing timestamps to GMT timezone
#'
#' Each value is rewritten as the same instant at a UTC offset of zero.
#'
#' A value whose UTC offset is unknown cannot be converted: which time it is in
#' GMT depends on the offset.  It is returned as it is, its offset still
#' unknown.
#'
#' Nor can a value that stops before the fields its offset moves.  An offset
#' of whole hours moves the hour, and one with minutes moves the minute too, so
#' `"2020-01-01T10+05:30"`, which lies between 04:30 and 05:30 in UTC, has no
#' single UTC hour, and a date with an offset other than zero has no single UTC
#' date.  Such a value is returned as it is, at its own offset, as a value with
#' an unknown offset is.  A value at offset zero needs no conversion.
#'
#' @param x object to coerce to GMT time
#'
#' @return A time object adjusted to GMT time, in which the values that could
#'   be converted have the offset zero and the others are unchanged
#'
#' @examples
#' to_gmt(as.parttime(c("2015-04-13T23:30:00+02:00", "2015-04-13T02:30:00-05:00")))
#'
#' # an hour at an offset with minutes has no single hour in UTC
#' to_gmt(as.parttime("2015-04-13T10+05:30"))
#'
#' @export
to_gmt <- function(x) {
  UseMethod("to_gmt")
}



#' @export
to_gmt.matrix <- function(x) {
  # A row with no offset is not moved, nor one that lacks a field the offset
  # moves, and either is kept out of the reflow so that every field of it comes
  # back as it was.
  off <- offset_minutes(x[, "tzhour"])
  convertible <- !is.na(off) & (
    off == 0 |
      (!is.na(x[, "hour"]) & (off %% 60 == 0 | !is.na(x[, "min"])))
  )
  x[which(convertible), ] <- shift_to_utc(x[which(convertible), , drop = FALSE])
  x
}



# The rows of a field matrix with their offset subtracted from the fields,
# which are reflowed, and the offset set to zero.  The offset says how far
# ahead of UTC the recorded time is, so reaching UTC subtracts it: 23:30+02:00
# is 21:30Z.  Working in whole minutes avoids floating-point drift from
# fractional hours, and `%/%` / `%%` split the offset consistently for
# negative values (-345 minutes gives -6 hours and 15 minutes).  An unknown
# hour or minute stays unknown, so a row that lacks a field the offset moves
# keeps only the part of the shift its known fields can take.
shift_to_utc <- function(x) {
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
