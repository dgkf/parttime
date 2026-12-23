#' Impute a partial time object with a timestamp or specific fields
#'
#' @param x a datetime-like object to impute
#' @param time a datetime-like object to use for imputation
#' @param tz a character timezone name for imputation, a character value to use
#'   as the timezone part of the datetime or an numeric minute offset.
#' @param ... additional individual named fields to impute. Can be one of
#'   "year", "month", "day", "hour", "min", "sec", "tzhour"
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
impute_time_min <- function(x, tz = "-1200", ...) {
  impute_time(x, time = time_min(), tz = tz, ...)
}



#' @rdname impute_time
#' @export
impute_date_min <- function(x, ..., res = "day") {
  impute_time_min(x, ..., res = res)
}



#' @rdname impute_time
#' @export
impute_time_max <- function(x, tz = "+1400", ...) {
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



#' @param res the highest resolution datetime field used for imputation. Either
#'   a character value represented the highest resolution field or \code{NULL}
#'   to impute all fields. For the \code{impute_date} family of functions,
#'   defaults to \code{"day"}, or \code{NULL} otherwise.
#'
#' @rdname impute_time
#' @export
impute_time.partial_time <- function(x, time, tz = "GMT", ..., res = NULL) {
  dots <- list(...)
  validate_tz(tz)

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

  } else if ("partial_time" %in% class(time)) {
    impute_pttm <- time
  } else {
    impute_pttm <- as.parttime(as.character(time))
  }

  if (!is.null(res)) {
    fields <- seq_len(match(res, datetime_parts, nomatch = length(datetime_parts)))
    vctrs::field(impute_pttm, "pttm_mat")[, -fields] <- NA_integer_
  }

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

  # resolve tz against the imputed local date-time where tzhour is still missing
  mat <- vctrs::field(x, "pttm_mat")
  tz_na <- is.na(mat[, "tzhour"]) & !x_na
  vctrs::field(x, "pttm_mat")[tz_na, "tzhour"] <- resolve_tz_for_matrix(mat, tz, tz_na)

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



#' @export
impute_time.matrix <- function(x, time, tz = "GMT", ...) {
  validate_tz(tz)
  if (is.character(time)) time <- as.parttime(time)

  time <- as.matrix(time)
  time <- time[, datetime_parts, drop = FALSE]

  xna <- is.na(x[, datetime_parts, drop = FALSE])
  x[, datetime_parts][xna] <- matrix(rep(time, nrow(x)), ncol = ncol(time), byrow = TRUE)[xna]

  mat <- x[, datetime_parts, drop = FALSE]
  tz_na <- is.na(mat[, "tzhour"])
  x[tz_na, "tzhour"] <- resolve_tz_for_matrix(mat, tz, tz_na)

  x
}



validate_tz <- function(tz) {
  if (!is.character(tz)) return(invisible(tz))
  offset <- suppressWarnings(as.numeric(tz))
  named <- !is.na(tz) & is.na(offset)
  if (any(named) && !all(tz[named] %in% OlsonNames())) {
    stop("Invalid timezone. Use `OlsonNames()` to see a list of valid time zones.")
  }
  invisible(tz)
}



pttm_mat_to_posixct <- function(mat) {
  lubridate::make_datetime(
    year = mat[, "year"],
    month = mat[, "month"],
    day = mat[, "day"],
    hour = mat[, "hour"],
    min = mat[, "min"],
    sec = mat[, "sec"],
    tz = "UTC"
  )
}



resolve_tz_for_matrix <- function(mat, tz, rows = is.na(mat[, "tzhour"])) {
  validate_tz(tz)
  if (!any(rows)) return(numeric(0))
  tz <- vctrs::vec_recycle(tz, nrow(mat))[rows]
  if (!is.character(tz) || !any(!is.na(tz) & is.na(suppressWarnings(as.numeric(tz))))) {
    return(interpret_tz(tz) / 60)
  }
  at <- pttm_mat_to_posixct(mat[rows, , drop = FALSE])
  interpret_tz(tz, at = at) / 60
}



#' Interpret a timezone as an offset in minutes
#'
#' A numeric value is already an offset and passes through.  A character value is
#' either the `"+HHMM"` form, which is read directly, or a timezone name, which
#' `gmtoff()` resolves at `at`.  The two forms may be mixed in one vector.
#'
#' @param tz a numeric offset in minutes, or a character vector of `"+HHMM"`
#'   offsets and timezone names
#' @param at a `POSIXt` or `Date` vector giving the instant at which timezone
#'   names are resolved, recycled with `tz`
#' @return A numeric vector of offsets in minutes, `NA` where `tz` is.  An
#'   unrecognised timezone name is an error rather than `NA`, so a mistyped one
#'   is not silently read as an unknown offset.
#' @noRd
interpret_tz <- function(tz, at = lubridate::as_datetime("1970-01-01 00:00:00 GMT")) {
  if (!is.character(tz)) return(tz)
  if (!length(tz)) return(numeric(0))

  offset <- suppressWarnings(as.numeric(tz))
  named <- !is.na(tz) & is.na(offset)

  if (any(named)) {
    validate_tz(tz)
    if (!length(at)) return(numeric(0))
    recycled <- vctrs::vec_recycle_common(tz, at)
    tz <- recycled[[1]]
    at <- recycled[[2]]
    offset <- suppressWarnings(as.numeric(tz))
    named <- !is.na(tz) & is.na(offset)
  }

  offset <- ((abs(offset) %/% 100) * 60 + abs(offset) %% 100) * sign(offset)
  for (z in unique(tz[named])) {
    idx <- named & tz == z
    offset[idx] <- gmtoff(z, at = at[idx])
  }
  offset
}
