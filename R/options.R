#' Options that parttime reads
#'
#' @description
#' parttime reads three options.  None is set when the package loads: an
#' option that is unset takes the default given here.
#'
#' @section `parttime.assume_tz_offset`:
#' The UTC offset given to a value that was recorded without one, such as
#' `"2019-07-01T10:00"`.  The default is UTC, so that a script gives the same
#' result on every computer, whatever time zone it is run in.
#'
#' The offset is assumed when a value is made (by [as.parttime()] or
#' [parttime()]), so changing the option does not change values that already
#' exist.  A value that was recorded with an offset keeps it.
#'
#' The option takes one of:
#'
#' * unset (`NULL`), `0`, `"UTC"`, `"GMT"` or `"Z"`: assume UTC.
#' * a number: a fixed offset in minutes, such as `-240` for four hours behind
#'   UTC.
#' * text: a fixed offset written as `"+HHMM"` (`"+0530"`, `"-0400"`),
#'   `"+HH:MM"` (`"+05:30"`) or `"+HH"` (`"-04"`).  In the `"+HHMM"` form the
#'   sign and a leading zero may be left out (`"530"`); the other two forms
#'   need the sign and both digits of the hour.
#' * `NA` (or `NaN`): assume nothing.  The offset stays unknown, so two such
#'   values a few hours apart cannot be put in order, and the value does not
#'   convert to a `POSIXct`.
#'
#' The size of the offset is not checked, only that the minutes of a text form
#' are below 60.  Any other text is an error, among it a bare number such as
#' `"5"`, which does not say whether it counts hours or minutes.
#'
#' The `tz` argument of [impute_time()] and the functions beside it is read in
#' the same way.
#'
#' A time zone name such as `"America/New_York"` is an error of class
#' `parttime_invalid_argument` here.  An assumed offset is read whenever a
#' value is made, and a zone's offset depends on the date-time, which a
#' partial value may not settle.  A zone name is accepted by the `tz` of
#' [impute_time()] and the functions beside it, which find the zone's offset
#' at each value they complete.  Handling of time zones in comparisons and
#' conversions, including local time and the uncertainty of an offset that
#' was not recorded, is planned for a later version.
#'
#' @section `parttime.print_verbose`:
#' `TRUE` or `FALSE` (the default): whether a value is printed with the fields
#' that are unknown, shown as `?`, where they are otherwise left out.
#'
#' @section `parttime.as_error`:
#' A character vector of the classes of parttime's warnings to raise as errors
#' instead, with the same class, so that a script stops where data would
#' otherwise pass with a warning.  The default, unset or `character(0)`, raises
#' them all as warnings.  The classes are:
#'
#' * `parttime_impute_unknown_year`: an imputation gave an unknown year its
#'   placeholder, 0000 or 9999 (see [impute_time()]).
#' * `parttime_impossible_date`: a value was read, as text or as fields, and
#'   names no real date-time, so it was made `NA`: a day past the end of its
#'   month (`"2021-02-29"`, `"2020-02-31"`), a week its year does not have, day
#'   366 of a year that is not a leap year, or a UTC offset with no time.
#' * `parttime_parse_failure`: text that no parser read, so it was made `NA`.
#'   This includes a component out of its range, such as month 13
#'   (`"2020-13"`) or hour 25 (`"T25:00"`), which the formats do not accept.
#'
#' * `parttime_week_resolution`: an ISO 8601 week date with no weekday, such as
#'   `"2009-W02"`, was read by [as.parttime()] and kept only the fields its
#'   seven days share (see [parse_iso8601_datetime()]).  It is raised when the
#'   parser's `warn` is `TRUE`, the default.
#'
#' `parttime_impossible_date` and `parttime_parse_failure` come from
#' `as.parttime()` and `as.timespan()` with `on.na = "warning"`, the default,
#' where `on.na = "error"` raises them as errors of the same classes.
#'
#' Anything other than a character vector of these classes is an error of
#' class `parttime_invalid_argument`, raised by [as.parttime()],
#' [as.timespan()] and the imputation functions whether or not a warning
#' would be raised.
#'
#' @examples
#' as.parttime("2019-07-01T10:00") < as.parttime("2019-07-01T11:00+02:00")
#'
#' # a fixed offset, with the option restored afterwards
#' old <- options(parttime.assume_tz_offset = "+0200")
#' as.parttime("2019-07-01T10:00") < as.parttime("2019-07-01T11:00+02:00")
#' options(old)
#'
#' # stop on an unknown year imputed to its placeholder
#' old <- options(parttime.as_error = "parttime_impute_unknown_year")
#' try(impute_date_min(parttime(NA, 3, 1)))
#' options(old)
#'
#' @name parttime_options
#' @aliases parttime.assume_tz_offset parttime.print_verbose parttime.as_error
NULL



# The classes of the warnings that the option parttime.as_error can raise as
# errors
parttime_warning_classes <- c(
  "parttime_impute_unknown_year", "parttime_impossible_date",
  "parttime_parse_failure", "parttime_week_resolution"
)

# The classes the option parttime.as_error names, checked: anything but a
# character vector of parttime_warning_classes is an error
as_error_classes <- function() {
  as_error <- getOption("parttime.as_error")
  if (is.null(as_error)) return(character(0))
  unknown <- if (is.character(as_error)) setdiff(as_error, parttime_warning_classes)
  if (!is.character(as_error) || anyNA(as_error) || length(unknown)) {
    stop(errorCondition(
      paste0(
        "The option `parttime.as_error` must be a character vector of ",
        "the classes ", spoken_list(parttime_warning_classes, quote = TRUE),
        if (length(unknown) && !anyNA(unknown)) {
          paste0("; it names ", spoken_list(unknown, quote = TRUE))
        },
        "."
      ),
      class = c("parttime_invalid_argument", "parttime_error")
    ))
  }
  as_error
}

# Raise a warning of class `class`, or an error of that class where the option
# parttime.as_error names it
signal_parttime <- function(message, class) {
  if (class %in% as_error_classes()) {
    stop(errorCondition(message, class = c(class, "parttime_error"), call = NULL))
  }
  warning(warningCondition(message, class = c(class, "parttime_warning"), call = NULL))
}



# The offset, in minutes, assumed for a value recorded without one: `NA` when
# none is to be assumed.  An unset option is UTC.
assumed_tz_offset <- function() {
  opt <- getOption("parttime.assume_tz_offset")
  if (is.null(opt)) return(0)
  as_offset_minutes(opt, "The option `parttime.assume_tz_offset`")
}



# One UTC offset that a user supplied, in minutes: `NA` when it is `NA`, which
# asks that no offset be assumed.  `what` names the option or argument it came
# from and begins an error message.
as_offset_minutes <- function(x, what) {
  one_value <- is.atomic(x) && length(x) == 1
  if (!one_value || !(is.numeric(x) || is.character(x) || is.na(x))) {
    stop(errorCondition(
      paste0(
        what, " must be one number of minutes, one offset as text such as ",
        "\"+0530\", or NA. See `?parttime_options`."
      ),
      class = c("parttime_invalid_argument", "parttime_error"),
      call = NULL
    ))
  }

  if (is.na(x)) return(NA_real_)
  if (is.numeric(x)) {
    if (!is.finite(x)) {
      stop(errorCondition(
        paste0(what, " must be a finite number of minutes."),
        class = c("parttime_invalid_argument", "parttime_error"),
        call = NULL
      ))
    }
    return(as.numeric(x))
  }
  offset_text_minutes(x, what)
}



# The ways an offset is written as text.  Each pattern captures the sign, the
# hours and the minutes, in that order.
offset_text_forms <- c(
  # "+HHMM"; the sign and a leading zero may be left out
  "^([+-]?)([0-9]{1,2})([0-5][0-9])$",
  # "+HH:MM"
  "^([+-])([0-9]{2}):([0-5][0-9])$",
  # "+HH", which has no minutes to capture
  "^([+-])([0-9]{2})()$"
)



# The minutes of UTC offsets written as text, `NA` where the text is `NA`.
# Text that is not an offset is an error, which begins with `what`.
offset_text_minutes <- function(txt, what) {
  read <- read_offset_text(txt)
  if (any(read$not_offset)) {
    stop(errorCondition(
      paste0(
        what, " is \"", txt[read$not_offset][1], "\", which is not \"UTC\", ",
        "\"GMT\", \"Z\" or a \"+HHMM\", \"+HH:MM\" or \"+HH\" offset. ",
        "A time zone name is supported only by the `tz` of the imputation ",
        "functions. See `?parttime_options`."
      ),
      class = c("parttime_invalid_argument", "parttime_error"),
      call = NULL
    ))
  }
  read$minutes
}

# The minutes of UTC offsets written as text (`NA` where the text is `NA`),
# and `not_offset`, whether each text is something other than an offset
read_offset_text <- function(txt) {
  minutes <- rep(NA_real_, length(txt))
  minutes[txt %in% c("UTC", "GMT", "Z")] <- 0

  for (form in offset_text_forms) {
    i <- grep(form, txt)
    size <- as.numeric(sub(form, "\\2", txt[i])) * 60 +
      as.numeric(sub(form, "\\3", txt[i])) %|NA|% 0
    # subtracted from zero so that "-0000" is not a negative zero
    minutes[i] <- ifelse(sub(form, "\\1", txt[i]) == "-", 0 - size, size)
  }

  list(minutes = minutes, not_offset = !is.na(txt) & is.na(minutes))
}
