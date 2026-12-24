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
#'   offset of `time` is set aside and `tz` is imputed in its place.  An offset
#'   is imputed only into a value that imputation leaves complete to the
#'   second: a value left with an unknown field, as `impute_date()` leaves the
#'   time of day, keeps an unknown offset unknown.  A recorded offset is
#'   always kept.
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
    impute_dots <- dots[names(dots) %in% datetime_parts]

    # trigger error for missing time if dots don't include imputation fields
    if (!length(impute_dots)) time

    field_args <- rep(list(NA_real_), length(datetime_parts))
    names(field_args) <- datetime_parts
    for (nm in names(impute_dots)) {
      field_args[[nm]] <- impute_dots[[nm]]
    }
    impute_mat <- do.call(field_matrix_of, field_args)
    assert_valid_impute_fields(impute_mat)
  } else {
    impute_mat <- vctrs::field(as.parttime(time), "pttm_mat")
  }

  if (!is.null(res)) {
    fields <- seq_len(resolution_field(res))
    impute_mat[, -fields] <- NA_real_
  }

  tzhour_na <- is.na(impute_mat[, "tzhour"])
  impute_mat[tzhour_na, "tzhour"] <- tz / 60

  # recycle imputed field matrix to length of x
  rownames(impute_mat) <- NULL
  impute_mat <- vctrs::vec_recycle(impute_mat, length(x))

  # fill in imputed fields, retaining entirely NA values
  x_na <- is.na(x)
  recorded <- vctrs::field(x, "pttm_mat")
  recorded[x_na, ] <- NA
  i_na <- is.na(recorded)
  vctrs::field(x, "pttm_mat")[i_na] <- impute_mat[i_na]
  x[x_na] <- NA

  # normalize improper days back to month max
  x <- normalize_month_day(x)
  normalized <- vctrs::field(x, "pttm_mat")

  # propagate uncertainty back into imputed fields where necessary
  x <- propagate_na(x)

  # Restore fields the value already recorded (after day normalization) when
  # propagation erased them, including a recorded UTC offset.  A value left
  # with no date and no time carries no offset.
  mat <- vctrs::field(x, "pttm_mat")
  lost <- !is.na(recorded) & is.na(mat)
  mat[lost] <- normalized[lost]
  vctrs::field(x, "pttm_mat") <- clear_empty_tz(mat)

  x
}



# Stop with a classed error naming the offending field when any row of an
# imputation field matrix holds an invalid field value.
assert_valid_impute_fields <- function(m) {
  invalid <- invalid_datetime_fields(m)
  bad <- which(!is.na(invalid$reason))
  if (!length(bad)) return(invisible(m))

  i <- bad[[1L]]
  stop(errorCondition(
    paste0(
      "Invalid imputation value for `", invalid$field[[i]], "`: ",
      invalid$reason[[i]], "."
    ),
    class = c("parttime_invalid_field_value", "parttime_error")
  ))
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
impute_time.matrix <- function(x, time, tz = "GMT", ..., res = NULL) {
  cols <- colnames(x) %in% datetime_parts
  pttm <- new_partial_time(as_field_matrix(x[, cols, drop = FALSE]))
  imputed <- impute_time.partial_time(pttm, time, tz = tz, ..., res = res)
  x[, datetime_parts] <- vctrs::field(imputed, "pttm_mat")
  x
}
