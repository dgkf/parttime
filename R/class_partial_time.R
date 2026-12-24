#' @importFrom methods setClass
methods::setClass("partial_time")



#' Create a parttime object
#'
#' @details
#' A `parttime` object (short for its class name, `partial_time`), is a vector
#' representation of a numeric matrix containing rows for each vector element
#' and a column for each datetime field.
#'
#' To inspect the internal representation of a `partial_time` class vector, you
#' can use `vctrs::field(<pttm>, "pttm_mat")`.
#'
#' A value that names no real date-time is made `NA`, with a warning that says
#' why, as [as.parttime()] does for text that names none.  That is a value
#' with:
#'
#' * a month outside 1 to 12, a day outside 1 to 31, an hour outside 0 to 23, a
#'   minute outside 0 to 59, or seconds outside 0 to under 60;
#' * a day past the end of its month, such as 30 February, or 29 February in a
#'   year that is not a leap year.  An unknown month allows 31 days, and
#'   February of an unknown year allows 29;
#' * a year, month, day, hour or minute that is not a whole number.  Only the
#'   seconds hold a fraction;
#' * a UTC offset outside -12:00 to +14:00, unless it is the assumed offset;
#' * a field that is infinite or `NaN`.
#'
#' The same check is made when a partial time is created by `parttime()`, or by
#' [as.parttime()] from text in any `format`, from a matrix or from a `Date`.
#' A `POSIXct` or `POSIXlt` is checked in the same way but for its offset, which
#' is the one the time zone database gives for that date-time and is kept
#' whatever it is.  Assigning to a field of an existing vector is not checked
#' in this way: `x[, "month"] <- 13` carries over into the next year.
#'
#' @section In a data frame:
#' A `partial_time` vector is one column of a data frame, as it is of a tibble.
#' `data.frame()`, `cbind()` and `merge()` of data frames, `df$t <- x`, taking
#' rows, printing, [summary()][summary.partial_time] and `write.csv()` work with
#' the column; `write.csv()` writes the text of
#' [as.character()][as.character.partial_time].
#'
#' Three base functions do not ask a column for its missing values or its text
#' unless it is a plain vector, and a `partial_time` is a record.  They do not
#' see the column as they would see a `Date`:
#'
#' * `na.omit(df)` keeps a row whose partial time is missing, without a
#'   warning.  Use `df[!is.na(df$t), ]`.
#' * `complete.cases(df)` stops with an error.  Use `!is.na(df$t)`, with
#'   `complete.cases()` of the other columns where they matter.
#' * `as.matrix(df)` stops with an error.  Turn the column into text first:
#'   `df$t <- as.character(df$t)`.
#'
#' @param year numeric vector to use for partial time year component
#' @param month numeric vector to use for partial time month component
#' @param day numeric vector to use for partial time day component
#' @param hour numeric vector to use for partial time hour component
#' @param min numeric vector to use for partial time min component
#' @param sec numeric vector to use for partial time sec component
#' @param tzhour numeric vector to use for partial time tzhour component, the
#'   UTC offset in hours.  The default is the assumed offset, which is UTC
#'   unless the option `parttime.assume_tz_offset` says otherwise; see
#'   [parttime_options].
#'
#' @return A `partial_time` object. See Details section for further information.
#'
#' @examples
#' parttime(2019)
#' parttime(2019, 3, 4, 10, 30, 15.5, tzhour = 5.5)
#'
#' # one value for each element; `NA` is a field that is not known
#' parttime(year = c(2019, 2020), month = c(3, NA))
#'
#' @export
parttime <- function(
  year = NA, month = NA, day = NA, hour = NA, min = NA, sec = NA,
  tzhour = assumed_tz_offset() / 60
) {
  # handle special case when no arguments are provided
  args <- as.list(sys.call()[-1])
  if (!length(args)) return(parttime(NA)[0])

  as.parttime(field_matrix_of(year, month, day, hour, min, sec, tzhour))
}



# Check that a datetime field value is a numeric vector or an all-NA logical
# vector.
check_numeric_field <- function(x, arg) {
  is_all_na_logical <- is.logical(x) && all(is.na(x))
  if (!is.numeric(x) && !is_all_na_logical) {
    stop(errorCondition(
      paste0(
        "`", arg, "` must be numeric (or `NA`), not ",
        paste(class(x), collapse = "/"), "."
      ),
      class = c("parttime_invalid_field_type", "parttime_error")
    ))
  }
  invisible(x)
}



# The field matrix of values given one field at a time, each field recycled to
# the length of the longest.
field_matrix_of <- function(year, month, day, hour, min, sec, tzhour) {
  raw <- list(
    year = year, month = month, day = day,
    hour = hour, min = min, sec = sec, tzhour = tzhour
  )
  for (nm in datetime_parts) {
    check_numeric_field(raw[[nm]], nm)
    raw[[nm]] <- as.double(raw[[nm]])
  }
  fields <- do.call(vctrs::vec_recycle_common, unname(raw))
  matrix(
    unlist(fields),
    ncol = length(fields),
    dimnames = list(rep(NA_character_, length(fields[[1]])), datetime_parts)
  )
}



#' Summarise a partial time vector
#'
#' Counts the values of a `partial_time` vector by how much of a date-time each
#' records.  The counts are exact.  No earliest or latest value is given,
#' because partial values do not all have an order.
#'
#' @param object A `partial_time` vector.
#' @param ... Not used.
#'
#' @return A named integer vector with four counts:
#'
#' * `Length`, the number of values;
#' * `Complete`, the values that record every field, from the year to the
#'   seconds and the UTC offset;
#' * `Partial`, the values that record some fields and not others, as
#'   [has_partial()] finds them.  A value with a full date and time and no UTC
#'   offset is one of them;
#' * `NA's`, the values that record no date and no time, for which [is.na()] is
#'   `TRUE`.
#'
#' `Complete`, `Partial` and `NA's` add up to `Length`.  `summary()` of a data
#' frame shows the four counts for a `partial_time` column.
#'
#' @examples
#' x <- as.parttime(c("2019", "2019-03-04T10:30:15", "2019-03-04T10:30:15Z", NA))
#' summary(x)
#' summary(data.frame(id = 1:4, t = x))
#'
#' @export
summary.partial_time <- function(object, ...) {
  missing <- is.na(object)
  partial <- unname(has_partial(object)) & !missing
  c(
    Length = length(object),
    Complete = sum(!missing & !partial),
    Partial = sum(partial),
    "NA's" = sum(missing)
  )
}



# Clear the UTC offset on rows that record no date or time field.
clear_empty_tz <- function(fields) {
  dt <- colnames(fields) != "tzhour"
  empty <- rowSums(!is.na(fields[, dt, drop = FALSE])) == 0L
  if (any(empty)) {
    fields[empty, "tzhour"] <- NA_real_
  }
  fields
}



# A partial time holding a field matrix that is already in the form
# `as_field_matrix()` gives.  A row with no date or time field is wholly
# missing and carries no UTC offset.
new_partial_time <- function(fields) {
  vctrs::new_rcrd(
    fields = list(pttm_mat = clear_empty_tz(fields)),
    class = "partial_time"
  )
}



# The field matrix of a partial time from a matrix a caller supplies: numbers
# stored as doubles, in exactly the columns of `datetime_parts`, which are
# found by name and put in that order.  A logical matrix that holds only `NA`
# is what `matrix(NA, ...)` makes, and says nothing a number would not.
as_field_matrix <- function(x) {
  all_missing <- is.logical(x) && all(is.na(x))
  if (!is.numeric(x) && !all_missing) {
    stop(
      "A matrix cast to a partial_time must be numeric, and this one is ",
      typeof(x), ".",
      call. = FALSE
    )
  }

  cols <- colnames(x)
  absent <- setdiff(datetime_parts, cols)
  repeated <- unique(cols[duplicated(cols)])
  extra <- setdiff(cols, datetime_parts)
  problems <- if (is.null(cols)) {
    "its columns are not named"
  } else {
    c(
      if (length(absent)) paste0("it has no ", spoken_list(absent, quote = TRUE)),
      if (length(repeated)) {
        paste0("it has more than one ", spoken_list(repeated, quote = TRUE))
      },
      if (length(extra)) {
        paste0("it has ", spoken_list(extra, quote = TRUE), ", which is not a field")
      }
    )
  }
  if (length(problems)) {
    stop(
      "A matrix cast to a partial_time has one named column for each of ",
      spoken_list(datetime_parts, quote = TRUE), ", in any order, but ",
      paste(problems, collapse = "; "), ".",
      call. = FALSE
    )
  }

  x <- x[, datetime_parts, drop = FALSE]
  storage.mode(x) <- "double"
  if (is.null(rownames(x)) && nrow(x) > 0L) {
    rownames(x) <- rep(NA_character_, nrow(x))
  }
  x
}



# The fields that hold whole numbers.  Only the seconds hold a fraction of
# their unit, and the offset holds its minutes as a fraction of an hour.
whole_number_fields <- c("year", "month", "day", "hour", "min")



# The least and greatest value of each field that has a fixed range.  They are
# the ranges the parsers' patterns read, which have no hour 24.  Seconds run
# from 0 to under 60, with no sixty-first second, and are checked beside these.
datetime_field_limits <- rbind(
  month = c(least = 1, most = 12),
  day = c(least = 1, most = 31),
  hour = c(least = 0, most = 23),
  min = c(least = 0, most = 59)
)



#' Find values that name no real date-time
#'
#' The check every way of making a partial time shares.  A value is refused
#' when a field is not a finite number, when a field other than the seconds
#' holds a fraction, when a field is outside its range, and when
#' `is_impossible_datetime()` refuses it as it refuses parsed text: a day past
#' the end of its month, or a UTC offset outside -12:00 to +14:00.  An offset
#' equal to the assumed one is the user's choice, as it is for parsed text, and
#' is not judged.  The year has no range.
#'
#' @param m a field matrix, as `as_field_matrix()` gives it
#' @param judge_offset whether the range of the offset is judged.  It is for an
#'   offset somebody wrote, and not for one the time zone database gave for a
#'   date-time, which is real whatever it is
#' @return A list with two character vectors of length `nrow(m)`: `field`, the
#'   name of the offending field, and `reason`, why the row names no real
#'   date-time (both `NA` where the row names one)
#' @noRd
invalid_datetime_fields <- function(m, judge_offset = TRUE) {
  out <- list(
    field = rep(NA_character_, nrow(m)),
    reason = rep(NA_character_, nrow(m))
  )

  for (field in datetime_parts) {
    value <- m[, field]
    out <- note_invalid_field(
      out, is.nan(value) | is.infinite(value), field, value,
      "is not a finite number"
    )
  }

  for (field in whole_number_fields) {
    value <- m[, field]
    out <- note_invalid_field(
      out, value %% 1 != 0, field, value, "is not a whole number"
    )
  }

  for (field in rownames(datetime_field_limits)) {
    least <- datetime_field_limits[field, "least"]
    most <- datetime_field_limits[field, "most"]
    value <- m[, field]
    out <- note_invalid_field(
      out, value < least | value > most, field, value,
      paste0("is not from ", least, " to ", most)
    )
  }

  out <- note_invalid_field(
    out, m[, "sec"] < 0 | m[, "sec"] >= 60, "sec", m[, "sec"],
    "is not from 0 to under 60"
  )

  # the offset that is not written beside a value is the assumed one
  judged <- m
  judged[!judge_offset | !tz_offset_is_written(m[, "tzhour"]), "tzhour"] <- NA
  impossible <- which(is.na(out$reason))
  impossible <- impossible[is_impossible_datetime(judged[impossible, , drop = FALSE])]

  if (length(impossible)) {
    # judged again without the offset, which leaves the day as the only fault
    judged[, "tzhour"] <- NA
    past_end <- is_impossible_datetime(judged[impossible, , drop = FALSE])
    out$field[impossible] <- ifelse(past_end, "day", "tzhour")
    out$reason[impossible] <- ifelse(
      past_end,
      paste("day", m[impossible, "day"], "is past the end of its month"),
      paste(
        "UTC offset", tz_offset_text(m[impossible, "tzhour"], sep = ":"),
        "is outside -12:00 to +14:00"
      )
    )
  }

  out
}

invalid_datetime_reason <- function(m, judge_offset = TRUE) {
  invalid_datetime_fields(m, judge_offset = judge_offset)$reason
}



# `out` (`list(field, reason)`), with the fault of `field` noted on the rows
# that are `bad` and have no reason yet.  A row whose `bad` is `NA` holds no
# value to fault.
note_invalid_field <- function(out, bad, field, value, fault) {
  new <- which(bad & is.na(out$reason))
  out$field[new] <- field
  out$reason[new] <- paste(field, value[new], fault)
  out
}



# A partial time from a field matrix in the form `as_field_matrix()` gives,
# with the rows that name no real date-time made `NA` and reported through
# `on.na`.  `judge_offset` is as for `invalid_datetime_reason()`.
checked_partial_time <- function(fields, on.na = "warning", judge_offset = TRUE) {
  signal <- on_na_handler(on.na)
  reason <- invalid_datetime_reason(fields, judge_offset = judge_offset)
  invalid <- !is.na(reason)
  if (any(invalid)) {
    fields[invalid, ] <- NA
    stops <- identical(signal, stop_user) || identical(signal, stop)
    report_na(signal, invalid_datetime_message(reason, made_na = !stops), "parttime_impossible_date")
  }

  new_partial_time(fields)
}



# What `on.na` is told about the values that name no real date-time: how many,
# and the reasons of the first few.  `made_na` is whether a result is returned
# with those values as `NA`, which an error does not do.
invalid_datetime_message <- function(reason, made_na = TRUE) {
  bad <- which(!is.na(reason))
  shown <- utils::head(bad, 5)
  paste0(
    wrap(
      if (made_na) {
        "Values that name no real date-time were made NA "
      } else {
        "Values name no real date-time "
      },
      sprintf(
        "(%.f of %.f (%.1f%%)). ",
        length(bad), length(reason), length(bad) / length(reason) * 100
      ),
      "The first of them:"
    ),
    "\n\n",
    paste0("    element ", shown, ": ", reason[shown], collapse = "\n"),
    if (length(bad) > length(shown)) "\n    ...",
    "\n"
  )
}



# The function that signals values made `NA`, from the `on.na` argument of
# `as.parttime()` and `as.timespan()`: a function of one argument, the message
# about those values.  Anything that names no such function is refused here,
# before a value is read.
on_na_handler <- function(on.na) {
  if (is.null(on.na)) {
    on.na <- "suppress"
  }

  if (is.character(on.na) && length(on.na) == 1L) {
    on.na <- switch(on.na,
      warning = warn_user,
      error = stop_user,
      suppress = identity,
      NULL
    )
  }

  if (!is.function(on.na)) {
    stop(
      "Invalid argument passed to `on.na`. See ?as.parttime for details.",
      call. = FALSE
    )
  }

  on.na
}



# `warning()` and `stop()` for a condition about the values a user gave.  They
# name no call: the call would be the internal cast the values went through.
warn_user <- function(...) {
  warning(..., call. = FALSE)
}

# Signal `message` through `on.na` (from on_na_handler()): the warning and the
# error of `on.na` carry `class`, the warning becoming an error where the
# option parttime.as_error names it, and any other function is given the
# message alone
report_na <- function(on.na, message, class) {
  if (identical(on.na, warn_user) || identical(on.na, warning)) {
    signal_parttime(message, class)
  } else if (identical(on.na, stop_user) || identical(on.na, stop)) {
    stop(errorCondition(message, class = c(class, "parttime_error"), call = NULL))
  } else {
    on.na(message)
  }
}

stop_user <- function(...) {
  stop(..., call. = FALSE)
}
