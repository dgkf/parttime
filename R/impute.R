#' Impute a partial time object with a timestamp or specific fields
#'
#' @param x a datetime-like object to impute
#' @param time the time to impute from: a `partial_time`, or a value that
#'   [as.parttime()] converts to one, such as text, a `Date` or a `POSIXct`.
#'   A `POSIXct` gives its time of day and its own UTC offset, and a `Date`
#'   gives a date only.  Text with no offset takes the assumed one, as any
#'   value read from text does (see [parttime_options]).
#' @param tz the UTC offset to impute where neither `x` nor `time` has one: a
#'   number of minutes, text among `"UTC"`, `"GMT"`, `"Z"`, `"+HHMM"`,
#'   `"+HH:MM"` and `"+HH"`, or `NA` to leave the offset unknown.  It is read
#'   as the option `parttime.assume_tz_offset` is (see [parttime_options]), so
#'   a time zone name is an error.  When `res` stops before the offset, the
#'   offset of `time` is set aside and `tz` is imputed in its place.
#' @param ... additional individual named fields to impute. Can be one of
#'   "year", "month", "day", "hour", "min", "sec", "tzhour"
#'
#' @details
#' `impute_time_min()` and `impute_time_max()` give the earliest and the latest
#' time a value can denote.  Where the offset of a value is unknown they impute
#' the offset at which a clock time comes first, +14:00, and last, -12:00.
#' `impute_time_mid()` imputes UTC there.
#'
#' @return a new `partial_time` with specified fields imputed by values provided
#'   by the imputation `time`
#'
#' @rdname impute_time
#'
#' @export
impute_time <- function(x, time, tz, ...) {
  UseMethod("impute_time")
}



#' @rdname impute_time
#' @export
impute_date <- function(x, time, ..., res = "day") {
  impute_time(x, time = time, ..., res = res)
}




#' @rdname impute_time
#' @export
impute_time_min <- function(x, tz = "+1400", ...) {
  impute_time(x, time = time_min(), tz = tz, ...)
}



#' @rdname impute_time
#' @export
impute_date_min <- function(x, ..., res = "day") {
  impute_time_min(x, ..., res = res)
}



#' @rdname impute_time
#' @export
impute_time_max <- function(x, tz = "-1200", ...) {
  impute_time(x, time = time_max(), tz = tz, ...)
}



#' @rdname impute_time
#' @export
impute_date_max <- function(x, ..., res = "day") {
  impute_time_max(x, ..., res = res)
}



#' @rdname impute_time
#' @export
impute_time_mid <- function(x, tz = "GMT", ...) {
  impute_time(x, time = time_mid(), tz = tz, ...)
}



#' @rdname impute_time
#' @export
impute_date_mid <- function(x, ..., res = "day") {
  impute_time_mid(x, ..., res = res)
}



#' @rdname impute_time
#' @export
impute_time.default <- function(x, time, tz = "GMT", ...) {
  impute_time(as.parttime(x), time, tz = tz, ...)
}



#' @rdname impute_time
#' @export
impute_time.POSIXt <- function(x, time, tz = "GMT", ...) {
  impute_time(as.parttime(x), time, tz = tz, ...)
}



#' @param res the last field to impute: one of `"year"`, `"month"`, `"day"`,
#'   `"hour"`, `"min"`, `"sec"` and `"tzhour"`, or `NULL` to impute every
#'   field, which `"tzhour"` does too.  Anything else is an error.  For the
#'   `impute_date` family of functions, defaults to `"day"`, or `NULL`
#'   otherwise.
#'
#' @rdname impute_time
#' @export
impute_time.partial_time <- function(x, time, tz = "GMT", ..., res = NULL) {
  dots <- list(...)
  tz <- as_offset_minutes(tz, "`tz`")

  if (missing(time)) {
    impute_pttm <- parttime(NA)
    impute_dots <- dots[names(dots) %in% colnames(vctrs::field(impute_pttm, "pttm_mat"))]

    # trigger error for missing time if dots don't include imputation fields
    if (!length(impute_dots)) time
    impute_dots <- do.call(vctrs::vec_recycle_common, impute_dots)
    impute_pttm <- vctrs::vec_recycle(impute_pttm, length(impute_dots[[1]]))

    # fill out new imputations with input
    for (i in names(impute_dots)) {
      vctrs::field(impute_pttm, "pttm_mat")[, i] <- impute_dots[[i]]
    }

  } else {
    impute_pttm <- as.parttime(time)
  }

  if (!is.null(res)) {
    fields <- seq_len(resolution_field(res))
    vctrs::field(impute_pttm, "pttm_mat")[, -fields] <- NA_integer_
  }

  tzhour_na <- is.na(vctrs::field(impute_pttm, "pttm_mat")[, "tzhour"])
  vctrs::field(impute_pttm, "pttm_mat")[tzhour_na, "tzhour"] <- tz / 60


  # recycle imputed partial_time to length of x
  impute_pttm <- vctrs::vec_recycle(impute_pttm, length(x))

  # fill in imputed fields, retaining entirely NA values
  x_na <- is.na(x)
  i_na <- is.na(vctrs::field(x, "pttm_mat"))
  tzhour <- vctrs::field(x, "pttm_mat")[, "tzhour"]
  vctrs::field(x, "pttm_mat")[i_na] <- vctrs::field(impute_pttm, "pttm_mat")[i_na]
  x[x_na] <- NA

  # normalize improper days back to month max
  x <- normalize_month_day(x)

  # propagate uncertainty back into imputed fields where necessary
  x <- propagate_na(x)

  # An offset the value recorded says how to read its clock; it is not a finer
  # component of the time, so it stays when a component before it is unknown.
  # A value left with no date and no time has no clock for it to read.
  mat <- vctrs::field(x, "pttm_mat")
  datetime <- setdiff(colnames(mat), "tzhour")
  kept <- !is.na(tzhour) & rowSums(!is.na(mat[, datetime, drop = FALSE])) > 0
  vctrs::field(x, "pttm_mat")[kept, "tzhour"] <- tzhour[kept]

  x
}



# The position among `datetime_parts` of the field that a resolution names.
resolution_field <- function(res) {
  if (!is.character(res) || length(res) != 1 || !res %in% datetime_parts) {
    stop(
      "`res` must be one of ", spoken_list(datetime_parts, quote = TRUE),
      ", or NULL to impute every field",
      if (is.character(res) && length(res) == 1) paste0("; it is \"", res, "\""),
      ".",
      call. = FALSE
    )
  }
  match(res, datetime_parts)
}



#' @export
impute_time.matrix <- function(x, time, tz = "GMT", ...) {
  tz <- as_offset_minutes(tz, "`tz`")
  if (!is.matrix(time)) time <- as.matrix(as.parttime(time))
  time <- time[, datetime_parts, drop = FALSE]

  time[is.na(time[, "tzhour"]), "tzhour"] <- tz / 60

  xna <- is.na(x[,datetime_parts])
  x[, datetime_parts][xna] <- matrix(rep(time, nrow(x)), ncol = ncol(time), byrow = TRUE)[xna]

  x
}
