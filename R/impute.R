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
  tz <- interpret_tz(tz)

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

  tzhour_na <- is.na(vctrs::field(impute_pttm, "pttm_mat")[, "tzhour"])
  vctrs::field(impute_pttm, "pttm_mat")[tzhour_na, "tzhour"] <- tz %/% 60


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



#' @export
impute_time.matrix <- function(x, time, tz = "GMT", ...) {
  tz <- interpret_tz(tz)
  if (is.character(time)) time <- as.parttime(time)

  time <- as.matrix(time)
  time <- time[, datetime_parts, drop = FALSE]

  time[is.na(time[, "tzhour"]), "tzhour"] <- tz / 60

  xna <- is.na(x[,datetime_parts])
  x[, datetime_parts][xna] <- matrix(rep(time, nrow(x)), ncol = ncol(time), byrow = TRUE)[xna]

  x
}



impute_partial_time_to_chr <- function(x, time, ...) {
  if (!"partial_time" %in% class(x)) x <- as.parttime(x)

  if (!missing(time)) {
    if (is.character(time))
      time <- parse_iso8601_datetime(time)
    if (any(is.na(time)))
      stop("time parameter with must specify a complete timestamp.")
  }

  fields <- rbind(
    attr(x, "field"),
    if (!missing(time)) time,
    attr(x, "impute"),
    parse_iso8601_datetime("0000-01-01T01:00:00.000Z")
  )

  fields <- as.list(apply(fields, 2, Find, f = Negate(is.na)))

  with(fields, sprintf(
    "%04.f-%02.f-%02.f %02.f:%02.f:%02.f.%03.f +%02.f%02.f",
    year, month, day, hour, min,
    sec %/% 1, sec %% 1 * 1000,
    tzhour %/% 1, tzhour %/% 1 * 60
  ))
}



#' Interpret a timezone as an offset in minutes
#'
#' A numeric value is already an offset and passes through.  A character value is
#' either the `"+HHMM"` form, which is read directly, or a timezone name, which
#' `gmtoff()` resolves.  The two forms may be mixed in one vector.
#'
#' @param tz a numeric offset in minutes, or a character vector of `"+HHMM"`
#'   offsets and timezone names
#' @return A numeric vector of offsets in minutes, `NA` where `tz` is.  An
#'   unrecognised timezone name is an error rather than `NA`, so a mistyped one
#'   is not silently read as an unknown offset.
#' @noRd
interpret_tz <- function(tz) {
  if (!is.character(tz)) return(tz)
  offset <- suppressWarnings(as.numeric(tz))
  named <- !is.na(tz) & is.na(offset)
  offset <- ((abs(offset) %/% 100) * 60 + abs(offset) %% 100) * sign(offset)
  if (any(named)) {
    offset[named] <- vapply(tz[named], gmtoff, numeric(1), USE.NAMES = FALSE)
  }
  offset
}
