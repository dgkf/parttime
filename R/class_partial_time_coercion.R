#' Coerce an object to a parttime object
#'
#' @details
#' A value that names no real date-time, such as month 13 or 30 February, is
#' made `NA` and reported through `on.na`, whatever `x` is and whatever
#' `format` read it; the Details of [parttime()] list what is refused.
#'
#' @param x an object for coersion
#' @param format a `function` or `character` value that reads a character
#'   `x`.  The parsers of the package, listed in the
#'   [Parsers](https://humanpred.github.io/parttime/reference/index.html#parsers)
#'   section of the reference index, are:
#'
#'   * [parse_iso8601_datetime()], the default, which reads ISO 8601;
#'   * [parse_cdisc_datetime()], which reads the CDISC SDTM form, with `-`
#'     for a component that is unknown before a known one (`"2003---15"`);
#'   * [parse_to_parttime_matrix()], which reads text with a regular
#'     expression.
#'
#'   A `function` should accept a character vector and return a matrix of
#'   parttime components.  A `character` value is a Perl regular expression,
#'   read by [parse_to_parttime_matrix()], whose named capture groups give
#'   the components: `year`, `month`, `day`, `hour`, `min`, `sec` and
#'   `tzhour`, for example `format = "^(?<year>\\d{4})$"`.  Anchor the
#'   pattern with `^` and `$`: without them it may match part of the text, so
#'   that `"12345"` would be read as the year 1234.  A pattern may name
#'   only some of them, and the fields it does not name are unknown.
#'
#'   The default parser reads ISO 8601 strictly, and does not read a month or
#'   a day written with one digit.  Such text is read with a pattern:
#'
#'   ```
#'   as.parttime(
#'     c("2024-7-3", "2022-5"),
#'     format = "^(?<year>\\d{4})(-(?<month>\\d{1,2})(-(?<day>\\d{1,2}))?)?$"
#'   )
#'   ```
#'
#'   gives 2024-07-03 and 2022-05.  See [parse_to_parttime_matrix()] for more
#'   details.
#' @param on.na a `function` used to signal a condition for new `NA` values
#'   introduced by coercion, a `character` value among `"error"`, `"warning"` or
#'   `"suppress"` (for silencing messages) or `NULL` equivalent to `"suppress"`.
#' @param ... Additional arguments passed to `format` when a function is
#'   provided.  The default parser takes `warn` and `expanded_years`: with
#'   `expanded_years = TRUE` it also reads a year below 0000 or above 9999
#'   written with a sign and five or six digits, such as `"+12345"`.  See
#'   [parse_iso8601_datetime()].
#'
#' @return `parttime` vector. See the Details section of \link{parttime} for
#'   further information.
#'
#' @examples
#' as.parttime(c("1985-10-18", "1991-08-23", "1996-09-26"))
#' # <partial_time<YMDhmsZ>[3]>
#' # [1] "1985-10-18" "1991-08-23" "1996-09-26"
#'
#' as.parttime(c("1234", "5678"), format = "^(?<year>\\d{4})$")
#' # <partial_time<YMDhmsZ>[2]>
#' # [1] "1234" "5678"
#'
#' # a year above 9999, which ISO 8601 writes with a sign, when asked
#' as.parttime(c("+12345", "-12345-06-07"), expanded_years = TRUE)
#' # <partial_time<YMDhmsZ>[2]>
#' # [1] "+12345"      "-12345-06-07"
#'
#' # a month and a day written with one digit or two
#' as.parttime(
#'   c("2024-7-3", "2022-5"),
#'   format = "^(?<year>\\d{4})(-(?<month>\\d{1,2})(-(?<day>\\d{1,2}))?)?$"
#' )
#' # <partial_time<YMDhmsZ>[2]>
#' # [1] "2024-07-03" "2022-05"
#'
#' # format function that returns a matrix of components
#' utf8_str <- function(x) intToUtf8(utf8ToInt(x) - 16)
#' as.parttime(c("B@@@@@@", "B@@A@@"), format = function(x) cbind(year = sapply(x, utf8_str)))
#' # <partial_time<YMDhmsZ>[2]>
#' # [1] "2000" "2010"
#'
#' # format function that returns a parttime object by first pre-processing input
#' as.parttime("B@@BB", format = function(x) as.parttime(utf8_str(x)))
#' # <partial_time<YMDhmsZ>[1]>
#' # [1] "2022"
#'
#' # format function that returns a parttime object by manual construction
#' as.parttime("AIII", format = function(x) parttime(year = as.numeric(utf8_str(x))))
#' # <partial_time<YMDhmsZ>[1]>
#' # [1] "1999"
#'
#' @export
as.parttime <- function(x, ..., format = parse_iso8601_datetime, on.na = "warning") {
  as_error_classes()
  # spoof a parttime class object for dispatch to prevent recursion since
  # parttime()  function uses as.parttime.matrix
  pttm <- structure(0L, class = "partial_time")
  vec_cast.partial_time(x, pttm, ..., format = format, on.na = on.na)
}



#' Cast to partial time object
#'
#' @inheritParams vctrs::vec_cast
#' @return A `partial_time` vector
#'
#' @importFrom vctrs vec_cast
#' @method vec_cast partial_time
#' @exportS3Method vec_cast partial_time
vec_cast.partial_time <- function(x, to, ...) {
  if (is.partial_time(x)) {
    return(x)
  }
  UseMethod("vec_cast.partial_time")
}



#' Default handler for casting to a partial time
#'
#' @inheritParams vctrs::vec_cast
#'
#' @return A `partial_time` vector
#'
#' @importFrom vctrs stop_incompatible_cast
#' @exportS3Method vec_cast.partial_time default
vec_cast.partial_time.default <- function(x, to, ...) {
  # Only missing values convert: `is.na()` of a list is TRUE for an element
  # that is NA, which says nothing of what the list holds.
  if (!is.null(x) && !(is.atomic(x) && all(is.na(x)))) {
    vctrs::stop_incompatible_cast(x, to, x_arg = "x", to_arg = "to")
  }
  # A missing value takes no assumed offset, as `vctrs::vec_init()` and a
  # missing `Date` give none.
  vctrs::vec_recycle(parttime(NA, tzhour = NA), size = length(x))
}



#' Cast a Date to a partial time
#'
#' A `Date` carries a year, month and day and no time of day, so the time
#' components are missing rather than zero.  It names a calendar date rather
#' than an instant, so it carries no UTC offset either and takes the assumed
#' one, which makes `as.parttime(as.Date("2001-01-01"))` and
#' `as.parttime("2001-01-01")` the same value.
#'
#' A partial date does not survive a `Date`: `"2001-01"` names a month, but
#' reading it gives the first day of that month, a day nobody collected.  The
#' `missing_*` arguments mark such components per element, so a vector holding a
#' mixture of precisions can be restored to the partial values it came from.
#'
#' @inheritParams vctrs::vec_cast
#' @inheritParams as.parttime
#' @param missing_year,missing_month,missing_day a logical vector, recycled to
#'   the length of `x`, marking the elements whose component was never
#'   collected.  A `Date` carries no time of day and names no instant, so the
#'   time components and the UTC offset are missing already and take no
#'   argument.
#'
#' @return A `partial_time` vector
#'
#' @examples
#' as.parttime(as.Date(c("2001-01-01", NA)))
#'
#' # the second value was collected to the month, so its day was never observed
#' as.parttime(
#'   as.Date(c("2001-01-15", "2001-02-01")),
#'   missing_day = c(FALSE, TRUE)
#' )
#'
#' @exportS3Method vec_cast.partial_time Date
vec_cast.partial_time.Date <- function(
    x, to, ...,
    missing_year = FALSE, missing_month = FALSE, missing_day = FALSE,
    on.na = "warning") {
  lt <- as.POSIXlt(x, tz = "UTC")
  assumed <- assumed_tz_offset() / 60
  size <- length(x)
  fields <- field_matrix_of(
    year = drop_component(lt$year + 1900L, missing_year, size, "missing_year"),
    month = drop_component(lt$mon + 1L, missing_month, size, "missing_month"),
    day = drop_component(lt$mday, missing_day, size, "missing_day"),
    hour = NA_real_,
    min = NA_real_,
    sec = NA_real_,
    # A missing date takes no assumed offset.  That would leave a value with no
    # date but an offset, which `is.na()` reads as present, where the character
    # cast gives `NA` throughout.
    tzhour = ifelse(is.na(lt$year), NA_real_, assumed)
  )
  checked_partial_time(fields, on.na = on.na)
}



#' Drop the components an input records but never collected
#'
#' @param observed the component as read from the input
#' @param drop a logical vector, recycled to `size`, marking the elements whose
#'   component is to be treated as never collected
#' @param size the length of the value being cast
#' @param arg the name of the argument `drop` came from, for error messages
#' @return `observed`, with the marked elements set to `NA`
#' @noRd
drop_component <- function(observed, drop, size, arg) {
  drop <- vctrs::vec_cast(drop, logical(), x_arg = arg)
  drop <- vctrs::vec_recycle(drop, size, x_arg = arg)
  if (anyNA(drop)) {
    stop("`", arg, "` marks which elements were never collected, so it cannot ",
         "itself be `NA`.", call. = FALSE)
  }
  observed[drop] <- NA
  observed
}



#' Cast a date-time to a partial time
#'
#' A `POSIXct` carries every component, including the UTC offset, which is read
#' from the value rather than assumed.  The offset is the one in force at that
#' instant, so a zone observing daylight saving gives different offsets either
#' side of the change.
#'
#' That offset is kept whatever it is.  The range of -12:00 to +14:00 that
#' [parttime()] holds a written offset to is not applied, because the time zone
#' database gives offsets outside it for some real date-times: the local mean
#' time of `Asia/Manila` in 1800 is 15:56 behind UTC, and that of
#' `America/Juneau` in 1850 is 15:02 ahead.
#'
#' Reading a value collected to a coarser precision fills the components below
#' it, so a day-precision observation arrives at midnight in some zone.  Every
#' component, the offset included, can be marked per element, so a column
#' holding a mixture of precisions can be restored to the partial values it came
#' from.
#'
#' @inheritParams vctrs::vec_cast
#' @inheritParams as.parttime
#' @param missing_year,missing_month,missing_day,missing_hour,missing_minute,missing_second,missing_tz
#'   a logical vector, recycled to the length of `x`, marking the elements whose
#'   component was never collected.
#'
#' @return A `partial_time` vector
#'
#' @examples
#' as.parttime(as.POSIXct("2001-06-15 10:30:15", tz = "UTC"))
#'
#' # a value collected only to the day, whose time of day is an artefact
#' as.parttime(
#'   as.POSIXct("2001-06-15 00:00:00", tz = "UTC"),
#'   missing_hour = TRUE, missing_minute = TRUE, missing_second = TRUE,
#'   missing_tz = TRUE
#' )
#'
#' @exportS3Method vec_cast.partial_time POSIXt
vec_cast.partial_time.POSIXt <- function(
    x, to, ...,
    missing_year = FALSE, missing_month = FALSE, missing_day = FALSE,
    missing_hour = FALSE, missing_minute = FALSE, missing_second = FALSE,
    missing_tz = FALSE, on.na = "warning") {
  lt <- as.POSIXlt(x)
  size <- length(x)
  fields <- field_matrix_of(
    year = drop_component(lt$year + 1900L, missing_year, size, "missing_year"),
    month = drop_component(lt$mon + 1L, missing_month, size, "missing_month"),
    day = drop_component(lt$mday, missing_day, size, "missing_day"),
    hour = drop_component(lt$hour, missing_hour, size, "missing_hour"),
    min = drop_component(lt$min, missing_minute, size, "missing_minute"),
    sec = drop_component(lt$sec, missing_second, size, "missing_second"),
    # `%z` renders the offset in force at that instant, which
    # `as.POSIXlt()$gmtoff` would too but `?DateTimeClasses` documents as
    # optional and `NA` where the platform does not supply it.
    tzhour = drop_component(
      offset_text_minutes(format(x, "%z"), "The UTC offset of `x`") / 60,
      missing_tz, size, "missing_tz"
    )
  )

  # The offset is what the time zone database gives for the date-time, so its
  # range is not judged: a zone's local mean time can be outside the range a
  # written offset is held to.
  checked_partial_time(fields, on.na = on.na, judge_offset = FALSE)
}





#' Coerce character date representations to parttime objects
#'
#' @param ... Additional arguments passed to \code{format} if a function is
#'   provided.
#' @inheritParams vctrs::vec_cast
#' @inheritParams as.parttime
#'
#' @return A `partial_time` vector
#'
#' @examples
#' dates <- c(
#'   NA,
#'   "2001",
#'   "2002-01-01",
#'   "2004-245", # yearday
#'   "2005-W13", # yearweek
#'   "2006-W02-5", # yearweek + weekday
#'   "2007-10-01T08",
#'   "2008-09-20T08:35",
#'   "2009-08-12T08:35.048", # fractional minute
#'   "2010-07-22T08:35:32",
#'   "2011-06-13T08:35:32.123", # fractional second
#'   "2012-05-23T08:35:32.123Z", # Zulu time
#'   "2013-04-14T08:35:32.123+05", # time offset from GMT
#'   "2014-03-24T08:35:32.123+05:30", # time offset with min from GMT
#'   "20150101T083532.123+0530" # condensed form
#' )
#'
#' as.parttime(dates)
#'
#' @exportS3Method vec_cast.partial_time character
vec_cast.partial_time.character <- function(
    x, to, ...,
    format = parse_iso8601_datetime, on.na = warning) {
  on.na <- on_na_handler(on.na)

  pttm_mat <- if (!is.function(format)) {
    # read even when there is no text, so that a pattern is always checked
    parse_to_parttime_matrix(x, regex = format)
  } else if (length(x) > 0L) {
    format(x, ...)
  } else {
    # parsing function is irrelevant if input has no length, just use default
    parse_to_parttime_matrix(NA_character_)[NULL, , drop = FALSE]
  }

  # a value the format read that names no real date-time is made `NA` by the
  # matrix cast, and reported below with the values that did not parse
  impossible <- attr(pttm_mat, "impossible")
  unresolved_week <- attr(pttm_mat, "unresolved_week")
  pttm_mat <- clean_parsed_parttime_matrix(pttm_mat)
  res <- as.parttime(pttm_mat, on.na = "suppress")

  known <- rowSums(!is.na(pttm_mat[, setdiff(datetime_parts, "tzhour"), drop = FALSE])) > 0L
  report_unparsed(on.na, x, res, known, impossible, unresolved_week)

  res
}



#' Cast a matrix to a partial time
#'
#' The matrix has one row for each value and one column for each field:
#' `year`, `month`, `day`, `hour`, `min`, `sec` and `tzhour` (the UTC offset in
#' hours).  The columns are found by name, so they may be in any order.  A
#' matrix that is not numeric, that lacks a field, names one twice or has any
#' other column is an error.  A logical matrix that holds only `NA`, which is
#' what `matrix(NA, ...)` makes, is taken as missing numbers.
#'
#' A row that names no real date-time is made `NA` throughout and reported
#' through `on.na`, as text that names none is; see the Details of
#' [parttime()] for what is refused.
#'
#' @inheritParams vctrs::vec_cast
#' @inheritParams as.parttime
#'
#' @return A `partial_time` vector
#'
#' @examples
#' fields <- cbind(
#'   year = c(2019, 2020), month = c(3, NA), day = c(4, NA),
#'   hour = NA, min = NA, sec = NA, tzhour = 0
#' )
#' as.parttime(fields)
#'
#' @exportS3Method vec_cast.partial_time matrix
vec_cast.partial_time.matrix <- function(x, to, ..., on.na = "warning") {
  checked_partial_time(as_field_matrix(x), on.na = on.na)
}



coerce_partial_time_to_POSIXlt <- function(x, tz = "GMT", ..., warn = TRUE) {
  if (warn) warn_partial(x)
  m <- vctrs::field(x, "pttm_mat")

  # The instant is counted in seconds from 1970-01-01 00:00 UTC by arithmetic
  # on the fields, not by reading them as text, which `strptime()` reads only
  # for years 0 to 9999.  The second is kept whole, fraction and all.
  days <- civil_to_days(m[, "year"] %|NA|% 0, m[, "month"] %|NA|% 1) +
    (m[, "day"] %|NA|% 1) - 1
  seconds <- days * 86400 +
    (m[, "hour"] %|NA|% 0) * 3600 +
    (m[, "min"] %|NA|% 0) * 60 +
    (m[, "sec"] %|NA|% 0) -
    offset_minutes(m[, "tzhour"] %|NA|% 0) * 60
  out <- as.POSIXlt(.POSIXct(unname(seconds), tz = "UTC"), tz = tz)

  # A value with no year, month, day or offset names no instant.  The zero put
  # in above for a missing year would otherwise be read as year 0.
  # Parsing leaves the offset missing when `parttime.assume_tz_offset` is `NA`,
  # which asks that none be assumed.
  instant <- c("year", "month", "day", "tzhour")
  out[rowSums(is.na(m[, instant, drop = FALSE])) > 0] <- NA
  out
}



#' Write a partial time as ISO 8601 text
#'
#' `as.character()` writes each value as ISO 8601 text in the extended form,
#' down to the last field it records: `"2019"`, `"2019-03"`,
#' `"2019-03-04T10:30:00"`.  It is what `paste()` and `write.csv()` use.  The
#' text is meant to be read back: [as.parttime()] gives the value it was
#' written from, when the option `parttime.assume_tz_offset` is the same at
#' both ends (see [parttime_options]).  For text to show a reader, use
#' [format()][format.partial_time].
#'
#' * Seconds keep their fraction, with as many decimals as the number has.
#' * The UTC offset is written, as `+05:30` or `-04:00`, only when it is known
#'   and is not the assumed offset, which is the rule `format()` and `print()`
#'   follow.  The two are compared in whole minutes, so an offset within half a
#'   minute of the assumed one is left out.  Reading the text fills the assumed
#'   offset in again.
#' * A field that is unknown before one that is known is written as `-`, the
#'   form of the CDISC standards: `"2003---15"` is the 15th of an unknown month
#'   of 2003.  [parse_cdisc_datetime()] reads that form and the default parser
#'   does not, so such a value is read back with
#'   `as.parttime(text, format = parse_cdisc_datetime)`.
#' * A year below 0000 is written with a `-` and a year above 9999 with a `+`,
#'   with four digits at least: `"-0044"`, `"-12345"`, `"+12345"`.  A year of
#'   five or six digits is an expanded year of ISO 8601, which the default
#'   parser reads only when asked, so such a value is read back with
#'   `as.parttime(text, expanded_years = TRUE)`.
#' * A missing value is `NA_character_`.
#'
#' The text is not read back when no parser has a form for it.  It is then read
#' as `NA`, with the warning [as.parttime()] gives for text it cannot parse,
#' and never as another value.  The values written in such a form are:
#'
#' * a value with no time of day and an offset to write: the year 2019, the
#'   month 2019-03 or the date 2019-03-04 at +05:30 when UTC is assumed, which
#'   are written `"2019+05:30"`, `"2019-03+05:30"` and `"2019-03-04+05:30"`.
#'   ISO 8601 has an offset only after a time;
#' * a year of seven digits or more, beyond -999999 to +999999, the range of
#'   the expanded years that the default parser reads;
#' * a value with a field unknown before a known one and a signed year,
#'   `"-0044---15"` or `"+12345---15"`.  The CDISC parser does not read a
#'   signed year;
#' * an offset outside -12:00 to +14:00, which a value cast from a `POSIXct` in
#'   the local mean time of its zone can hold.
#'
#' Two kinds of value are read back with another offset than they had:
#'
#' * a value whose offset is unknown, while an offset is assumed, has no offset
#'   to write and takes the assumed one when read;
#' * an offset that is not a whole number of minutes is written to the nearest
#'   minute.
#'
#' @param x A `partial_time` vector.
#' @param ... Not used.
#'
#' @return A character vector as long as `x`.
#'
#' @examples
#' x <- as.parttime(c("2019", "2019-03-04T10:30:15.25", "2019-03-04T10:30+05:30", NA))
#' as.character(x)
#' as.parttime(as.character(x))
#'
#' @export
as.character.partial_time <- function(x, ...) {
  out <- rep_len(NA_character_, length(x))
  known <- !is.na(x)
  out[known] <- iso8601_text(vctrs::field(x, "pttm_mat")[known, , drop = FALSE])
  out
}



# ISO 8601 text for each row of a field matrix, none of which is wholly
# unknown.  Each field is written down to the last one known, and an unknown
# field before that as `-`, which the CDISC parser reads.
iso8601_text <- function(m) {
  whole <- whole_number_fields
  fractional <- !is.na(m[, whole, drop = FALSE]) & m[, whole, drop = FALSE] %% 1 != 0
  if (any(fractional)) {
    stop(
      "A partial_time with a fractional ",
      spoken_list(whole[colSums(fractional) > 0], quote = TRUE),
      " cannot be written as text: only the seconds may hold a fraction.",
      call. = FALSE
    )
  }

  fields <- m[, c(whole, "sec"), drop = FALSE]
  text <- cbind(
    year = year_text(m[, "year"]),
    month = sprintf("%02.f", m[, "month"]),
    day = sprintf("%02.f", m[, "day"]),
    hour = sprintf("%02.f", m[, "hour"]),
    min = sprintf("%02.f", m[, "min"]),
    sec = second_text(m[, "sec"])
  )
  text[is.na(fields)] <- "-"
  text[] <- paste0(c("", "-", "-", "T", ":", ":")[col(text)], text)
  text[col(text) > max.col(!is.na(fields), ties.method = "last")] <- ""

  paste0(
    text[, "year"], text[, "month"], text[, "day"],
    text[, "hour"], text[, "min"], text[, "sec"],
    ifelse(
      tz_offset_is_written(m[, "tzhour"]),
      tz_offset_text(m[, "tzhour"], sep = ":"),
      ""
    )
  )
}



# Seconds as two digits and their fraction, with the digits it takes to read
# the same number back.  Fifteen significant digits write a number that was
# read from text with that many or fewer as it was read; seventeen tell any two
# doubles apart.  `format = "fg"` counts significant digits, never uses an
# exponent, drops trailing zeros and pads some results with spaces.
second_text <- function(sec) {
  out <- rep_len(NA_character_, length(sec))
  whole <- !is.na(sec) & sec %% 1 == 0
  out[whole] <- sprintf("%02.f", sec[whole])

  fraction <- !is.na(sec) & !whole
  out[fraction] <- trimws(formatC(sec[fraction], digits = 15, format = "fg"))
  inexact <- fraction
  inexact[fraction] <- as.numeric(out[fraction]) != sec[fraction]
  out[inexact] <- trimws(formatC(sec[inexact], digits = 17, format = "fg"))
  sub("^(\\d)\\.", "0\\1.", out)
}



# Whether a UTC offset in hours is written beside a value: when it is known and
# is not the assumed offset, which reading the text fills in again.  Compared
# in whole minutes, the precision the text holds.
tz_offset_is_written <- function(tzhour) {
  assumed <- assumed_tz_offset()
  !is.na(tzhour) & (is.na(assumed) | offset_minutes(tzhour) != round(assumed))
}



# A UTC offset in hours as a sign, the hours, `sep` and the minutes.  The hours
# and minutes are taken from the magnitude, because `%/%` and `%%` round
# towards minus infinity: -5.5 gives -6 and 0.5, which would read as -06:30.
# The sign is read after rounding to whole minutes, so an offset that rounds to
# zero takes `+` whichever side of zero it is on.  An unknown offset has no
# text and gives `NA`: a caller that chooses with `ifelse()` hands over every
# offset, the unknown ones among them.  `sprintf()` gives no text for no
# offsets, where `paste0()` would give `sep`.
tz_offset_text <- function(tzhour, sep) {
  minutes <- offset_minutes(tzhour)
  text <- sprintf(
    "%s%02.f%s%02.f",
    ifelse(minutes < 0, "-", "+"), abs(minutes) %/% 60, sep, abs(minutes) %% 60
  )
  text[is.na(minutes)] <- NA_character_
  text
}



#' @export
as.matrix.partial_time <- function(x, ...) {
  vctrs::field(x, "pttm_mat")
}



#' Convert a partial time to a date or a date-time
#'
#' `as.POSIXct()`, `as.POSIXlt()` and `as.double()` give the instant a value
#' names, and `as.Date()` gives the date of that instant.  `as.numeric()` calls
#' `as.double()`.
#'
#' These classes hold complete values, so a partial value does not convert
#' exactly:
#'
#' * a missing hour, minute or second is read as zero, so `"2019-03-04"`
#'   converts to midnight;
#' * a value with no year, no month or no day converts to `NA`;
#' * a value with no UTC offset names no instant and converts to `NA`.  A value
#'   has no offset only when it was made while the option
#'   `parttime.assume_tz_offset` was `NA`, or was given none; see
#'   [parttime_options].
#'
#' A conversion that meets one of these gives one warning.  `as.Date()` reads
#' the time of day only to place the instant, so it warns for a missing year,
#' month, day or offset and not for a missing time.  A value with a date and
#' no time of day names a date, not an instant: `as.Date()` gives the date
#' written, whatever its offset and whether or not it has one, with no
#' warning.  To choose the missing
#' values, fill them in with [impute_time()] before converting.  A value that
#' is wholly missing converts to `NA` without a warning.
#'
#' The UTC offset is taken out, so two values that name the same instant with
#' different offsets convert to the same result.  For a value with a time of
#' day, `as.Date()` gives the date of the instant on the clock of `tz`, which
#' is not always the date that was written: `"2019-03-04T23:30-05:00"` is
#' 04:30 UTC on 5 March, and converts to `2019-03-05`.
#'
#' The second is converted with its whole fraction, as far as a double holds
#' it (about a microsecond for a date in this century), and is not rounded:
#' `"2024-03-10T23:59:59.9996Z"` converts to a time in the last millisecond of
#' 10 March and to the date `2024-03-10`.  [format()][format.partial_time] shows
#' it truncated to the millisecond, as `23:59:59.999`.
#'
#' @param x A `partial_time` vector.
#' @param tz The time zone whose clock the result is shown on.  It does not
#'   change the instant.  `as.POSIXct()`, `as.POSIXlt()` and `as.double()` take
#'   it through `...`.
#' @param ... Ignored.
#' @param warn `TRUE` (the default) to warn when a value is partial.
#'
#' @return `as.POSIXct()` gives a `POSIXct` vector, `as.POSIXlt()` a `POSIXlt`
#'   vector and `as.Date()` a `Date` vector.  `as.double()` gives the seconds
#'   since 1970-01-01 00:00 UTC.
#'
#' @examples
#' x <- as.parttime(c("2019-03-04T10:30:00", "2019-03-04T10:30:00+05:30"))
#' as.POSIXct(x)
#' as.Date(x)
#'
#' # a date alone is partial: choose its time of day before converting
#' as.POSIXct(impute_time_min(as.parttime("2019-03-04")))
#'
#' @name partial_time_conversion
#' @export
as.POSIXlt.partial_time <- function(x, ..., warn = TRUE) {
  if (warn) warn_partial(x)
  coerce_partial_time_to_POSIXlt(x, ..., warn = FALSE)
}



#' @rdname partial_time_conversion
#' @export
as.Date.partial_time <- function(x, tz = "GMT", ..., warn = TRUE) {
  m <- vctrs::field(x, "pttm_mat")
  # A date with no time of day names a date, not an instant: it converts to
  # the date written, whatever its offset, known or not.
  written <- is.na(m[, "hour"]) &
    rowSums(is.na(m[, c("year", "month", "day"), drop = FALSE])) == 0
  if (warn) warn_partial(x, "year", "month", "day", "tzhour", skip = written)
  out <- as.Date(as.POSIXlt(x, tz = tz, ..., warn = FALSE))
  out[written] <- as.Date(
    civil_to_days(m[written, "year"], m[written, "month"]) + m[written, "day"] - 1
  )
  out
}



#' @rdname partial_time_conversion
#' @export
as.double.partial_time <- function(x, ..., warn = TRUE) {
  if (warn) warn_partial(x)
  as.numeric(as.POSIXlt(x, ..., warn = FALSE))
}



#' @rdname partial_time_conversion
#' @export
as.POSIXct.partial_time <- function(x, ..., warn = TRUE) {
  if (warn) warn_partial(x)
  as.POSIXct(as.POSIXlt(x, ..., warn = FALSE))
}



# A year as ISO 8601 writes it: four digits at least, and a sign when it is
# below 0000 or, as an expanded year, above 9999
year_text <- function(year) {
  sprintf("%s%04.f", year_sign(year), abs(year))
}

# The sign ISO 8601 writes before a year: `-` below 0000, `+` above 9999, and
# none for a year of four digits or a missing one
year_sign <- function(year) {
  ifelse(is.na(year) | (year >= 0 & year <= 9999), "", ifelse(year < 0, "-", "+"))
}
