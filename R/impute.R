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
#'   `"+HH:MM"` and `"+HH"`, a time zone name among [OlsonNames()], or `NA`
#'   to leave the offset unknown; one value, or one for each value of `x`,
#'   in which names, offsets and `NA` may be mixed.  An offset is read as the
#'   option `parttime.assume_tz_offset` is (see [parttime_options]).  A value
#'   given a zone takes the offset that the zone has at the value's imputed
#'   local date-time, so that New York gives -04:00 in June 2001 and -05:00
#'   in January.  A value read from text has the assumed offset, UTC by
#'   default, so it takes a zone only where that option is `NA`.  A local
#'   time that the zone skips, as its clocks are put
#'   forward, takes the offset after the change; one it shows twice, as they
#'   are put back, gets an unknown offset, since either is possible.  The
#'   zone is read to the second and the offset written to the minute,
#'   truncated, so a local time shown twice by offsets a few seconds apart,
#'   as in a change of local mean time, gets an unknown offset too.  Text or
#'   numbers of another class, such as `I("+0530")`, are read as their
#'   values; a factor, a date or a date-time is an error.  Text that is neither an offset nor a
#'   zone name, such as a misspelt name, is an error of class
#'   `parttime_invalid_argument`.  When `res` stops before the offset, the
#'   offset of `time` is set aside and `tz` is imputed in its place.  An offset
#'   is imputed only into a value that imputation leaves complete to the
#'   second: a value left with an unknown field, as `impute_date()` leaves the
#'   time of day, keeps an unknown offset unknown.  A recorded offset is
#'   always kept.
#' @param ... additional individual named fields to impute. Can be one of
#'   "year", "month", "day", "hour", "min", "sec", "tzhour".  The
#'   `impute_time_min()`, `impute_time_max()` and `impute_time_mid()` families
#'   impute from their own time, so a `time`, a field or any other argument
#'   given to them in `...` is an error of class `parttime_invalid_argument`;
#'   use `impute_time()` to impute given fields.  `impute_time()` given neither
#'   a `time` nor a field is an error of the same class.
#'
#' @param not_before,not_after bounds on the time imputed: `impute_time_min()`
#'   gives the earliest time that the known fields of a value allow and that is
#'   not before `not_before`, `impute_time_max()` the latest that is not after
#'   `not_after`, and `impute_time_mid()` takes both (see Details).  A bound never changes a known field: where no time the
#'   value allows meets it, the bound is set aside and the value is imputed as
#'   without one.  Each is a `POSIXct`, a `Date` or a `partial_time` known to
#'   the second, recycled to the length of `x`, and `NA` (or `NULL`, the
#'   default) is no bound; anything else is an error of class
#'   `parttime_invalid_argument`.  A bound with a UTC offset is a moment, met
#'   at the offset the result has: its own, or `tz` where it has none.  A bound
#'   with no offset, such as a `Date`, is a clock time at that offset; a `Date`
#'   is the start of its day as `not_before` and its last second as
#'   `not_after`.  A bound that is not finite is an error of class
#'   `parttime_invalid_argument`.
#'
#' @details
#' `impute_time_min()` and `impute_time_max()` give the earliest and the latest
#' time a value can denote.  Where the offset of a value is unknown they impute
#' the offset at which a clock time comes first, +14:00, and last, -12:00.
#' `impute_time_mid()` imputes UTC there.
#'
#' `impute_time_mid()` gives the time nearest the middle of the timespan a
#' value denotes ([as.timespan()]) that has every field the value knows, the
#' earlier of two that are as near: `"2019"` gives 2 July 2019 at 12:00,
#' `"2019-02"` 15 February at 00:00, and a known date its noon.  An unknown
#' year is the year 0000, as for `impute_time_min()`, and the middle is taken
#' within it.  With `not_before` or `not_after`, the middle is first moved
#' into the bounds, and the result is the time nearest it that the value
#' allows within them.  A bound supplies an unknown year to the middle as it
#' does to the minimum and the maximum, and the middle is then taken in that
#' year: 1 March of an unknown year, not before 10 February 2020, is 1 March
#' 2020 at 12:00.
#'
#' Where both bounds are given:
#'
#' * a `not_before` later than the `not_after` of the same value, both read
#'   at the value's offset, is an error of class `parttime_invalid_argument`.
#'   With a time zone name in `tz`, bounds with an offset are compared as
#'   instants; where both fall in an hour the zone shows twice, the later
#'   instant may read the earlier clock time, and the value is then imputed
#'   between the two clock times, the earlier first;
#' * a bound that no time the value allows meets on its own is set aside, and
#'   the other is kept;
#' * where each is met on its own but no time the value allows meets both,
#'   such as `"2019---07"` (the 7th of an unknown month of 2019) between 10
#'   and 20 May 2019, both are set aside and the middle is imputed as without
#'   them.
#'
#' A recorded day is never changed.  Where the year or month that would be
#' imputed does not have it, `impute_time_min()` and `impute_time_max()` take
#' the earliest and the latest that does: the maximum of 29 February of an
#' unknown year is in 9996, as 9999 is not a leap year.  The middle of the
#' 31st of an unknown month is 31 July, as the middle of a year is 2 July.
#' With any other
#' `time`, or fields given in `...`, the imputation names a date that does not
#' exist, which is an error of class `parttime_impute_day_conflict`.  A day that
#' is imputed is still the last of its month where the month is shorter.
#'
#' With a bound, the imputation takes what the bound says where the value
#' allows it: `"2020-11"` imputed with `impute_time_min()` and `not_before` at
#' 10:00 on 11 November 2020 gives that time, and with `not_before` on 6
#' December gives 1 November, as no time in November is after it.  A bound
#' gives an unknown year: 1 March of an unknown year, not before 10 February
#' 2020, is 1 March 2020.
#'
#' An unknown year that no bound supplies is given a placeholder: 0000 by
#' `impute_time_min()` and `impute_time_mid()`, and 9999 (9996 for 29
#' February) by `impute_time_max()`.  These functions then raise one warning of
#' class `parttime_impute_unknown_year` that counts the values; the option
#' `parttime.as_error` makes it an error (see [parttime_options]).  A value
#' that `up_to` leaves `NA`, and `impute_time()` with a `time` of its own, give
#' no warning.
#'
#' @return a new `partial_time` with specified fields imputed by values provided
#'   by the imputation `time`
#'
#' @examples
#' x <- as.parttime(c("2020-11", "2020-11-20"))
#' impute_time_min(x)
#' # a first dose given on 11 November: an event in November was not before it
#' impute_time_min(x, not_before = as.POSIXct("2020-11-11 10:00", tz = "UTC"))
#' impute_date_max(x, not_after = as.Date("2020-11-15"))
#'
#' # an unknown year takes its year from the bound
#' impute_date_min(parttime(NA, 3, 1), not_before = as.Date("2020-02-10"))
#'
#' # impute the day only, leaving NA where the month is unknown
#' impute_date_min(as.parttime(c("2020-11", "2020")), up_to = "day")
#'
#' # a time zone name: each value with no offset takes the offset the zone
#' # has then (a value read from text takes the assumed offset, UTC unless
#' # the option parttime.assume_tz_offset says otherwise)
#' impute_time_mid(parttime(2001, c(6, 1), tzhour = NA), tz = "America/New_York")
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
impute_time_min <- function(x, tz = "+1400", ..., res = NULL, up_to = "year",
                            not_before = NULL) {
  impute_fitted(
    x, time_min(), tz, list(...), res, fit = "later", up_to = up_to,
    not_before = not_before
  )
}



#' @rdname impute_time
#' @export
impute_date_min <- function(x, ..., res = "day") {
  impute_time_min(x, ..., res = res)
}



#' @rdname impute_time
#' @export
impute_time_max <- function(x, tz = "-1200", ..., res = NULL, up_to = "year",
                            not_after = NULL) {
  impute_fitted(
    x, time_max(), tz, list(...), res, fit = "earlier", up_to = up_to,
    not_after = not_after
  )
}



#' @rdname impute_time
#' @export
impute_date_max <- function(x, ..., res = "day") {
  impute_time_max(x, ..., res = res)
}



#' @rdname impute_time
#' @export
impute_time_mid <- function(x, tz = "GMT", ..., res = NULL, up_to = "year",
                            not_before = NULL, not_after = NULL) {
  impute_fitted(
    x, time_mid(), tz, list(...), res, fit = "nearest", up_to = up_to,
    not_before = not_before, not_after = not_after, mid = TRUE
  )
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
#' @param up_to the coarsest field to impute: one of `"year"` (the default,
#'   which imputes every field), `"month"`, `"day"`, `"hour"`, `"minute"` and
#'   `"second"`.  A value with an unknown field coarser than `up_to` is not
#'   imputed and gives `NA`: `impute_date_min(x, up_to = "day")` imputes only
#'   the day, and gives `NA` where the year or the month is unknown.
#'   [coarsest_unknown()] says which field each value would be imputed from.
#'
#' @rdname impute_time
#' @export
impute_time.partial_time <- function(x, time, tz = "GMT", ..., res = NULL,
                                     up_to = "year") {
  impute_parttime(x, time, tz, list(...), res, up_to = up_to)
}



# Stop for arguments in the `...` of impute_time_min(), impute_time_max(),
# impute_time_mid() or the impute_date_*() functions, which use none: a field
# is imputed from their own time, and any other is not theirs
stop_unused_dots <- function(dots) {
  nm <- names(dots)
  first <- if (is.null(nm)) "" else nm[[1L]]
  what <- if (first %in% datetime_parts) {
    paste0("The field `", first, "` cannot be given")
  } else if (nzchar(first)) {
    paste0("`", first, "` is not an argument of these functions and cannot be given")
  } else {
    "An argument without a name cannot be given"
  }
  stop(errorCondition(
    paste0(
      what, " to `impute_time_min()`, `impute_time_max()`, `impute_time_mid()` ",
      "or the `impute_date_*()` functions, which impute from their own time; ",
      "use `impute_time()` to impute given fields, such as ",
      "`impute_time(x, month = 1)`."
    ),
    class = c("parttime_invalid_argument", "parttime_error"),
    call = NULL
  ))
}

# The imputation of `impute_time()` on a matrix of fields, or on anything else
# cast to a `partial_time`, with the recorded day kept as `fit` says (see
# fit_recorded_day()).  The `impute_time_*()` functions call it, so `fit`
# never passes through the `...` of a method.
impute_fitted <- function(x, time, tz, dots, res = NULL, fit, up_to = "year",
                          not_before = NULL, not_after = NULL, mid = FALSE) {
  reserved <- intersect(names(dots), c("time", "fit", "not_before", "not_after"))
  if (length(reserved)) {
    why <- switch(
      reserved[[1L]],
      not_before = "is a bound of `impute_time_min()` and `impute_time_mid()` only",
      not_after = "is a bound of `impute_time_max()` and `impute_time_mid()` only",
      paste0(
        "cannot be given to `impute_time_min()`, `impute_time_max()`, ",
        "`impute_time_mid()` or the `impute_date_*()` functions, which impute ",
        "from their own time; use `impute_time()` to impute from another"
      )
    )
    stop(errorCondition(
      paste0("`", reserved[[1L]], "` ", why, "."),
      class = c("parttime_invalid_argument", "parttime_error")
    ))
  }
  if (length(dots)) stop_unused_dots(dots)
  if (is.matrix(x)) {
    cols <- colnames(x) %in% datetime_parts
    pttm <- new_partial_time(as_field_matrix(x[, cols, drop = FALSE]))
    imputed <- impute_fitted(pttm, time, tz, dots, res, fit, up_to, not_before, not_after, mid)
    x[, datetime_parts] <- vctrs::field(imputed, "pttm_mat")
    return(x)
  }

  as_error_classes()
  x <- as.parttime(x)
  not_before <- read_bound(not_before, "not_before", length(x))
  not_after <- read_bound(not_after, "not_after", length(x), end = TRUE)
  recorded <- vctrs::field(x, "pttm_mat")
  zones <- impute_zones(tz, length(x))
  lower <- local_bounds(not_before, recorded, zones)
  upper <- local_bounds(not_after, recorded, zones)
  bounds <- ordered_bounds(lower, upper)
  lower <- bounds$lower
  upper <- bounds$upper

  result <- impute_parttime(x, time, tz, dots, res, fit, up_to)
  mode <- if (mid) "mid" else if (identical(fit, "later")) "min" else "max"
  result <- impute_bounded(result, recorded, lower, upper, res, mode)
  bounded <- attr(result, "year_from_bound")
  attr(result, "year_from_bound") <- NULL
  # a bound may move a value given a zone to another offset of the zone
  vctrs::field(result, "pttm_mat") <- resolve_zone_offsets(
    vctrs::field(result, "pttm_mat"), recorded, zones$zone
  )

  placeholder <- is.na(recorded[, "year"]) & !is.na(result) & !bounded
  if (any(placeholder)) {
    signal_parttime(
      paste0(
        sum(placeholder), " value", if (sum(placeholder) > 1L) "s were" else " was",
        " imputed with an unknown year, given the placeholder year ",
        "0000 (minimum and middle) or 9999 (maximum).  Give `not_before` or ",
        "`not_after` to supply the year, or `up_to` to leave such values NA."
      ),
      "parttime_impute_unknown_year"
    )
  }
  result
}

# `dots` holds the fields given to impute; a missing `time` imputes those alone
impute_parttime <- function(x, time, tz, dots, res = NULL, fit = NULL,
                            up_to = "year") {
  as_error_classes()
  zones <- impute_zones(tz, length(x))
  too_coarse <- unknown_before(x, up_to)

  if (missing(time)) {
    impute_dots <- dots[names(dots) %in% datetime_parts]

    if (!length(impute_dots)) {
      stop(errorCondition(
        paste0(
          "`impute_time()` needs a `time` to impute from, or fields to impute, ",
          "such as `month = 1`."
        ),
        class = c("parttime_invalid_argument", "parttime_error"),
        call = NULL
      ))
    }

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

  # recycle imputed field matrix to length of x
  rownames(impute_mat) <- NULL
  impute_mat <- vctrs::vec_recycle(impute_mat, length(x))

  # the offset of `tz`; a zone's is found at the imputed value, below, and a
  # placeholder stands for it until then
  tzhour_na <- is.na(impute_mat[, "tzhour"])
  impute_mat[tzhour_na, "tzhour"] <- zones$minutes[tzhour_na] / 60
  zoned <- tzhour_na & !is.na(zones$zone)
  impute_mat[zoned, "tzhour"] <- 0

  # fill in imputed fields, retaining entirely NA values
  x_na <- is.na(x)
  recorded <- vctrs::field(x, "pttm_mat")
  recorded[x_na, ] <- NA
  i_na <- is.na(recorded)
  vctrs::field(x, "pttm_mat")[i_na] <- impute_mat[i_na]
  x[x_na] <- NA

  # A recorded day is kept: a year or month imputed where it does not exist
  # is moved to one where it does, or refused
  vctrs::field(x, "pttm_mat") <- fit_recorded_day(
    vctrs::field(x, "pttm_mat"), recorded, fit
  )

  # normalize improper imputed days back to month max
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
  mat <- clear_empty_tz(mat)
  zone <- ifelse(zoned, zones$zone, NA_character_)
  vctrs::field(x, "pttm_mat") <- resolve_zone_offsets(mat, recorded, zone)

  x[too_coarse] <- NA
  x
}

# Whether each value has an unknown field coarser than `up_to`, a name among
# field_long_names; anything else is an error
unknown_before <- function(x, up_to) {
  if (!is.character(up_to) || length(up_to) != 1L || !up_to %in% field_long_names) {
    stop(errorCondition(
      paste0(
        "`up_to` must be one of ", spoken_list(field_long_names), "."
      ),
      class = c("parttime_invalid_argument", "parttime_error")
    ))
  }
  coarser <- seq_len(match(up_to, field_long_names) - 1L)
  m <- vctrs::field(x, "pttm_mat")[, coarser, drop = FALSE]
  !is.na(x) & rowSums(is.na(m)) > 0L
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
      "`res` must be one of ", spoken_list(datetime_parts),
      ", or NULL to impute every field",
      if (is.character(res) && length(res) == 1) paste0("; it is \"", res, "\""),
      ".",
      call. = FALSE
    )
  }
  match(res, datetime_parts)
}



#' @export
impute_time.matrix <- function(x, time, tz = "GMT", ..., res = NULL,
                               up_to = "year") {
  impute_matrix(x, time, tz, list(...), res, up_to = up_to)
}

impute_matrix <- function(x, time, tz, dots, res = NULL, fit = NULL,
                          up_to = "year") {
  cols <- colnames(x) %in% datetime_parts
  pttm <- new_partial_time(as_field_matrix(x[, cols, drop = FALSE]))
  imputed <- impute_parttime(pttm, time, tz, dots, res, fit, up_to)
  x[, datetime_parts] <- vctrs::field(imputed, "pttm_mat")
  x
}



# The field matrix `filled`, made by imputing into `recorded`, with each
# recorded day kept.  Where an imputed year or month has no such day (the 31st
# of an imputed June, 29 February of an imputed 9999), `fit` says what to do:
# "earlier" and "later" move the imputed field back or on to the nearest year
# or month that has the day, the latest and earliest time the value can
# denote; "nearest" moves it to the nearer, and on where both are as near.
# With no `fit`, the imputation asked for a date that does not exist, which is
# an error.
fit_recorded_day <- function(filled, recorded, fit = NULL) {
  day <- recorded[, "day"]
  year_imputed <- is.na(recorded[, "year"]) & !is.na(filled[, "year"])
  month_imputed <- is.na(recorded[, "month"]) & !is.na(filled[, "month"])
  bad <- which(
    !is.na(day) & (year_imputed | month_imputed) &
      day > month_days(filled)
  )
  if (!length(bad)) return(filled)

  if (is.null(fit)) {
    i <- bad[[1L]]
    stop(errorCondition(
      sprintf(
        paste0(
          "Imputing %s would change the recorded day %d of element %d, ",
          "which that month does not have (%d of %d values)."
        ),
        if (is.na(filled[i, "year"])) {
          sprintf("month %02.f", filled[i, "month"])
        } else {
          paste0(year_text(filled[i, "year"]), sprintf("-%02.f", filled[i, "month"]))
        },
        as.integer(day[[i]]), i, length(bad), nrow(filled)
      ),
      class = c("parttime_impute_day_conflict", "parttime_error")
    ))
  }

  for (i in bad) {
    field <- if (month_imputed[[i]]) "month" else "year"
    candidates <- matrix(filled[i, c("year", "month")], nrow = 24L, ncol = 2L,
                         byrow = TRUE, dimnames = list(NULL, c("year", "month")))
    candidates[, field] <- filled[i, field] + fit_steps(fit)
    fits <- day[[i]] <= month_days(candidates) &
      candidates[, "month"] >= 1 & candidates[, "month"] <= 12
    filled[i, field] <- candidates[which(fits)[[1L]], field]
  }
  filled
}

# The steps from an imputed year or month to try, in order: only back for
# "earlier", only on for "later", and either for "nearest", on first.  A day
# is in one of any twelve months in a row, and in one of any eight years.
fit_steps <- function(fit) {
  steps <- switch(
    fit,
    earlier = -seq_len(12L),
    # never needed by impute_time_min(), the only function to fit "later": it
    # imputes January of year 0, a leap year, which has every day of every month
    later = seq_len(12L),
    nearest = as.vector(rbind(seq_len(12L), -seq_len(12L)))
  )
  rep_len(steps, 24L)
}
