#' slightly modified from parsedate - added 'secfrac' capture group
#'
#' `re_iso8601_expanded` also reads an expanded year, a sign and five or six
#' digits, when the date is in the extended form or is a year alone.  In the
#' basic form the digits of the year could not be told from the month's.
#'
#' @keywords internal
#'
re_iso8601_date_time <- paste0(
  "(?:",
    # {datesep} can be either `-` ({dash}) or ``, but must be consistent
    "(?<datesep>(?<dash>-)|)",
    "(?:(?<month>0[1-9]|1[0-2])",
      "(?:\\g{datesep}(?<day>[12]\\d|0[1-9]|3[01]))?",
    "|",
      "W(?<week>[0-4]\\d|5[0-3])(?:-?(?<weekday>[1-7]))?",
    "|",
      "(?<yearday>00[1-9]|0[1-9]\\d|[12]\\d{2}|3(?:[0-5]\\d|6[0-6]))",
    ")",
    # a `T` or a single whitespace announces a time, so a digit must follow it
    "(?<time>(?:T|\\s)(?=\\d)",
      "(?:",
        "(?:",
          "(?<hour>[01]\\d|2[0-3])",
          "(?:",
            # if {dash} captured, {timesep} must be `:`, else ``
            "(?<timesep>(?(<dash>):|))",
            "(?<min>[0-5]\\d)",
          ")?",
        "|",
          "24\\g{timesep}00",
        ")",
        "(?<frac>[\\.,]\\d++(?!:))?",
      ")?",
      "(?:",
        "\\g{timesep}",
        "(?<sec>",
          "[0-5]\\d",
          "(?<secfrac>[\\.,]\\d+)?",
        ")",
      ")?",
      "(?<tz>",
        "[zZ]",
      "|",
        "(?<tzpm>[\\+-])",
        "(?<tzhour>[01]\\d|2[0-3])",
        "(?:",
          # as for {timesep}, which is not set when the time has no minute
          "(?(<dash>):|)",
          "(?<tzmin>[0-5]\\d)",
        ")?",
      ")?",
    ")?",
  ")?$"
)

#' @rdname re_iso8601_date_time
re_iso8601 <- paste0(
  "^\\s*",
  "(?<year>[\\+-]?\\d{4}(?!\\d{2}\\b))",
  re_iso8601_date_time
)

#' @rdname re_iso8601_date_time
re_iso8601_expanded <- paste0(
  "^\\s*",
  # four digits first, so that what the default reads is read the same way
  "(?<year>[\\+-]?\\d{4}(?!\\d{2}\\b)|[\\+-]\\d{5,6}(?=-|$))",
  re_iso8601_date_time
)



#' Parse iso8601 datetime strings as parttime matrix
#'
#' @param x A \code{character} vector of iso8601 datetime strings
#' @param warn A `logical`: whether to warn of a value that is parsed but that
#'   a partial time holds only in part.  `parse_iso8601_datetime()` warns of a
#'   week with no weekday, of which only the fields its days share are kept,
#'   with the class `parttime_week_resolution` (see [parttime_options]);
#'   `parse_cdisc_datetime()` gives no such warning, and takes `warn` so that
#'   the parsers are called alike.  A value that cannot be parsed is reported
#'   by [as.parttime()] through `on.na`, whatever `warn` is.
#' @param expanded_years A `logical`: whether `parse_iso8601_datetime()` also
#'   reads a year below 0000 or above 9999, which ISO 8601 writes with a sign
#'   and five or more digits (`"+12345"`, `"-12345-06-07"`) by agreement
#'   between the parties that exchange the text.  Up to six digits are read,
#'   so the years run from -999999 to +999999; a signed year of seven digits
#'   or more is not parsed.  That also keeps a signed date in the basic form,
#'   such as `"+120190607"`, from being read as one large year.  Such a year
#'   is read in the
#'   extended form, with `-` between the parts of the date, or as a year
#'   alone, and not in the basic form, where the digits of the year could not
#'   be told from those of the month.  By default it is not read.  A year of
#'   four digits, with a sign or without (`"+2019"`, `"-0044"`), is read
#'   either way.
#' @param ... Additional arguments unused
#'
#' @details
#' A value that names no real date-time is not parsed: its row is `NA`
#' throughout, and the parser marks it in the attribute `impossible` of the
#' matrix, so that [as.parttime()] reports it through `on.na` with the class
#' `parttime_impossible_date`.  That covers a day past the end of its month
#' (`"2015-02-30"`, or `"2015-02-29"` and `"2015-366"` in a year that is not a
#' leap year), a week its year does not have, a UTC offset written in the text
#' that is outside -12:00 to +14:00, and an offset with no time.  A `format`
#' function of your own may set the attribute too, a logical vector with one
#' element for each value.
#'
#' Text that does not fit the format is also `NA` but is not marked, and is
#' reported with the class `parttime_parse_failure`.  So is a component out of
#' its range, such as month 13 or hour 25, which neither format reads, and a
#' `T` with no time after it.  Neither parser reads an hour of 24.  A component that is unknown allows whatever it could be: `"--02-29"`
#' is kept because the year may be a leap year, and `"2015---31"` because the
#' month may have 31 days.  The offset assumed from
#' `parttime.assume_tz_offset` (see [parttime_options]) is the user's choice and
#' is not checked.
#'
#' `parse_iso8601_datetime()` reads a `Z` after the time as UTC, and a
#' lowercase `z` too, which RFC 3339 allows.
#'
#' It reads a decimal fraction, written with a point or a comma, after the
#' last time component.  A fraction of an hour gives the minute and the second
#' (`"T08.5"` is 08:30:00) and a fraction of a minute gives the second
#' (`"T08:30.5"` is 08:30:30), both to the nanosecond.  A fraction with more
#' digits than a number holds, so that it would round up to the next hour,
#' minute or second (`"T08:30:59.99999999999999999"`), is kept a nanosecond
#' below it; the CDISC parser does the same for seconds.
#'
#' It converts a week date such as `"2006-W02-5"` by the ISO 8601 rule: week 1
#' is the week that holds 4 January, and weekday 1 is Monday.  The date can
#' fall in the calendar year before or after the year written, so
#' `"2009-W01-1"` is 29 December 2008.  A week that its year does not have is
#' not parsed: week 00, or week 53 of a year that has 52 (`"2019-W53-1"`).
#' A week with no weekday keeps the fields that all seven of its days share,
#' with a warning, because a partial time cannot hold a week: `"2009-W02"`
#' (5 to 11 January 2009) is 2009-01 with an unknown day, `"2005-W13"`
#' (28 March to 3 April 2005) is 2005 with an unknown month, and `"2009-W01"`
#' (29 December 2008 to 4 January 2009) has no year in common.  A week with no
#' field left, and no time, is `NA`, and is marked in the attribute
#' `unresolved_week` of the matrix.  One warning, of the class
#' `parttime_week_resolution`, names the weeks that keep their shared fields
#' and those made `NA`; [as.parttime()] does not report the latter again
#' through `on.na`.  [as.timespan()] reads such a week as the seven days from
#' its Monday.
#'
#' @return A matrix of capture fields discovered while parsing ISO8601-style
#'   datetimes.  The matrices of `parse_iso8601_datetime()` and
#'   `parse_cdisc_datetime()` have the attribute `impossible`, which is `TRUE`
#'   for each value read and judged to name no real date-time.  The matrix of
#'   `parse_iso8601_datetime()` also has the attribute `unresolved_week`,
#'   which is `TRUE` for each week with no weekday whose days share no year.
#'
#' @references
#' ["ISO_8601" on Wikipedia](https://en.wikipedia.org/wiki/ISO_8601)
#'
#' @rdname parse_parttime
#' @export
#'
parse_iso8601_datetime <- function(x, warn = TRUE, expanded_years = FALSE, ...) {
  assert_flag(expanded_years, "expanded_years")
  if (is.character(x)) {
    x <- parse_iso8601_matrix(x, expanded_years = expanded_years)
  }

  # a week its year does not have is not converted, nor warned about
  no_week <- is_missing_iso8601_week(x)

  # the date of a week and weekday, which may be in the year before or after
  i <- is_iso8601_weekday(x) & !no_week
  x[i, c("year", "month", "day")] <- recalc_ymd_from_weekday(x[i, , drop = FALSE])

  # a week with no weekday keeps the fields that all seven of its days share
  week_only <- matrix_field_cond(x, includes = "week", excludes = "weekday") & !no_week
  x[week_only, c("year", "month", "day")] <- recalc_ym_from_week(x[week_only, , drop = FALSE])
  # a week with no common year, and no time, is left with no field at all
  unresolved <- week_only & rowSums(!is.na(x[, setdiff(datetime_parts, "tzhour"), drop = FALSE])) == 0

  # day 366 is a day only of a leap year, and is not converted in any other
  i <- is_iso8601_yearday(x)
  no_yearday <- i & x[, "yearday"] == 366 & !lubridate::leap_year(x[, "year"])

  # add month, day when yearday available
  i <- i & !no_yearday
  x[i, c("month", "day")] <- recalc_md_from_yearday(x[i, , drop = FALSE])

  # a fraction of the hour gives min and sec, a fraction of the minute sec
  i <- is_iso8601_frac(x)
  x[i, c("min", "sec")] <- recalc_ms_from_frac(x[i, , drop = FALSE])

  impossible <- no_week | no_yearday | is_impossible_datetime(x)
  x[impossible, ] <- NA

  # one warning for the weeks with no weekday, which a partial time holds only
  # in part
  unresolved <- unresolved & !impossible
  if (warn) {
    warn_week_resolution(rownames(x), week_only & !unresolved & !impossible, unresolved)
  }

  # drop iso8601-specific columns, noting the rows read and judged impossible
  # (see mark_impossible()) and the weeks that kept no field
  out <- mark_impossible(x[, datetime_parts, drop = FALSE], impossible)
  attr(out, "unresolved_week") <- unname(unresolved)
  out
}



# Warn, with the class `parttime_week_resolution`, of the weeks with no
# weekday in the text `text`: those `kept` keep the fields their days share,
# and those `unresolved` keep none and are NA
warn_week_resolution <- function(text, kept, unresolved) {
  if (!any(kept | unresolved)) return(invisible())
  examples <- function(i) {
    paste0("'", utils::head(unique(text[i]), 5L), "'", collapse = ", ")
  }
  signal_parttime(wrap(
    "A partial time cannot hold an ISO 8601 week, so a week date with no ",
    "weekday keeps only what all seven days of the week share. ",
    if (any(kept)) {
      sprintf(
        "%.f kept the year, and the month where the week is inside one (%s). ",
        sum(kept), examples(kept)
      )
    },
    if (any(unresolved)) {
      sprintf(
        "%.f share no year and have no time, and were made NA (%s). ",
        sum(unresolved), examples(unresolved)
      )
    },
    "To avoid loss of datetime resolution, such partial dates are best ",
    "represented as timespans. See `?timespan`."
  ), "parttime_week_resolution")
}



#' Parse iso8601 datetime strings as timespan array
#'
#' @note A timespan array is an internal data structure used as the backend
#' representation of timespan objects. It consists of two parttime-like matrices
#' (with the addition of an "inclusive" column), one for the lower- and
#' upper-bounds of the timespan. Collectively, this amounts to a three
#' dimensional array.
#'
#' @inheritParams parse_iso8601_datetime
#' @return An array of the lower and upper bounds, with the attribute
#'   `impossible`, which is `TRUE` for each value read and judged to name no
#'   real date-time.
#'
#' @keywords internal
#'
parse_iso8601_datetime_as_timespan <- function(x, expanded_years = FALSE, ...) {
  assert_flag(expanded_years, "expanded_years")
  tmspn_arr <- array(
    NA_real_,
    dim = c(length(x), length(datetime_parts) + 1L, 2L),
    dimnames = list(x, c(datetime_parts, "inclusive"), c("lb", "ub"))
  )

  m <- parse_iso8601_matrix(x, expanded_years = expanded_years)
  impossible <- rep(FALSE, length(x))

  # user parttime handler where possible, uniquely handle yearweek format
  i <- matrix_field_cond(m, includes = "week", excludes = "weekday")
  parsed <- parse_iso8601_datetime(m[!i, , drop = FALSE])
  impossible[!i] <- attr(parsed, "impossible")
  m[!i, datetime_parts] <- parsed

  # impute yearweek + weekday with first day of the week for start
  parsed <- parse_iso8601_datetime(paste0(x[i], "-1"), expanded_years = expanded_years)
  impossible[i] <- attr(parsed, "impossible")
  m[i, datetime_parts] <- parsed
  tmspn_arr[, datetime_parts, "lb"] <- clean_parsed_parttime_matrix(m)
  tmspn_arr[, "inclusive", "lb"] <- 1

  # impute yearweek + weekday with last day of the week for end
  m[i, datetime_parts] <- parse_iso8601_datetime(
    paste0(x[i], "-7"), expanded_years = expanded_years
  )
  tmspn_arr[, datetime_parts, "ub"] <- minimally_increment(clean_parsed_parttime_matrix(m))
  tmspn_arr[, "inclusive", "ub"] <- !is.na(tmspn_arr[, "sec", "ub"])

  mark_impossible(tmspn_arr, impossible)
}



#' Parse an iso8601 datetime to a parttime-like matrix
#'
#' @note In addition to parttime matrix fields, the returned matrix has
#' additional columns for alternative iso8601 formats such as \code{yearday},
#' \code{yearweek} and \code{weakday}.
#'
#' @keywords internal
#'
parse_iso8601_matrix <- function(dates, expanded_years = FALSE) {
  regex <- if (expanded_years) re_iso8601_expanded else re_iso8601
  match_m <- parse_to_parttime_matrix(dates, regex = regex)
  tzhour <- captured_tz_offset(match_m)

  fields <- c("year", "month", "day", "week", "weekday", "yearday", "hour",
    "min", "frac", "sec", "tzhour")

  match_m <- match_m[, fields, drop = FALSE]

  # ISO 8601 writes a decimal fraction with a comma or a point
  decimal <- c("frac", "sec")
  match_m[, decimal] <- sub(",", ".", match_m[, decimal], fixed = TRUE)

  storage.mode(match_m) <- "numeric"
  match_m[, "sec"] <- cap_below(match_m[, "sec"], 60)
  match_m[, "tzhour"] <- tzhour

  match_m
}



#' Inspecting and manipulating intermediate iso8601 matrices
#'
#' An "iso8601 matrix" is a matrix of the various capture groups extraced from a
#' an iso8601 datetime string. These groups represent a superset of the fields
#' used by partial time objects, including representation for less common
#' datetime formats like yeardays, yearweeks or weekdays. Because the standard
#' provides a number of different combinations of fields that represent valid
#' strings, these functions serves to provide convenience functions for testing
#' or manipulating these less canonical representations.
#'
#' @param x A \code{numeric} matrix of possible iso8601 fields
#' @param fields A \code{character} vector of fields
#'
#' @section is_iso8601_* functions:
#' Test whether rows of the matrix represent a specific form, as evident by
#' non-missing values in specific fields.
#'
#' @keywords internal
#'
#' @name parse_iso8601_helpers
#' @rdname parse_iso8601_helpers
#'
is_iso8601_form <- function(x, fields) {
  apply(!is.na(x[, fields, drop = FALSE]), 1, all)
}

#' @keywords internal
#' @rdname parse_iso8601_helpers
is_iso8601_weekday <- function(x) {
  is_iso8601_form(x, c("year", "week", "weekday"))
}

#' @keywords internal
#' @rdname parse_iso8601_helpers
is_iso8601_yearday <- function(x) {
  is_iso8601_form(x, c("year", "yearday"))
}

#' @keywords internal
#' @rdname parse_iso8601_helpers
is_iso8601_frac <- function(x) {
  is_iso8601_form(x, "frac")
}

#' @section is_missing_iso8601_week:
#' Test whether rows of the matrix give a week that their year does not have.
#' A year has 52 or 53 ISO 8601 weeks, numbered from 1.
#'
#' @keywords internal
#' @rdname parse_iso8601_helpers
is_missing_iso8601_week <- function(x) {
  out <- !is.na(x[, "week"])
  year <- x[out, "year"]
  # 28 December is always in the last week of its year
  dec28 <- civil_to_days(year, 12) + 27
  last_week <- (dec28 - iso8601_week1_monday(year)) %/% 7 + 1
  out[out] <- x[out, "week"] < 1 | x[out, "week"] > last_week
  out
}

#' @section iso8601_week1_monday:
#' The Monday of week 1 of each year, in days from 1970-01-01.  The day counts
#' of `civil_to_days()` hold for any year, where `lubridate::make_date()`
#' gives wrong dates for the years of six digits that an expanded year can
#' have.
#'
#' @keywords internal
#' @rdname parse_iso8601_helpers
iso8601_week1_monday <- function(year) {
  jan4 <- civil_to_days(year, 1) + 3
  # 1970-01-01 was a Thursday, weekday 4 when Monday is 1
  jan4 - (jan4 + 3) %% 7
}

#' @section recalc_* functions:
#' Calculate canonical datetime fields from alternative representations
#'
#' `recalc_ymd_from_weekday()` follows ISO 8601: week 1 is the week that holds
#' 4 January, and a week runs from Monday (weekday 1) to Sunday (weekday 7).
#' The first days of week 1 can therefore be in the calendar year before, and
#' the last days of the last week in the calendar year after, so the year is
#' recalculated with the month and day.
#'
#' `recalc_ms_from_frac()` reads `frac` as a fraction of the last time field
#' written: of the hour when there is no minute, and of the minute otherwise.
#'
#' @keywords internal
#' @rdname parse_iso8601_helpers
#'
recalc_ymd_from_weekday <- function(x) {
  days_to_civil(
    iso8601_week1_monday(x[, "year"]) + (x[, "week"] - 1) * 7 + x[, "weekday"] - 1
  )
}

#' `recalc_ym_from_week()` gives, for a week with no weekday, the year and
#' the month that all seven of its days share, `NA` where they differ, and an
#' unknown day.
#'
#' @keywords internal
#' @rdname parse_iso8601_helpers
recalc_ym_from_week <- function(x) {
  week <- x[, c("year", "week"), drop = FALSE]
  first <- recalc_ymd_from_weekday(cbind(week, weekday = rep(1, nrow(x))))
  last <- recalc_ymd_from_weekday(cbind(week, weekday = rep(7, nrow(x))))

  year <- ifelse(first[, "year"] == last[, "year"], first[, "year"], NA_real_)
  month <- ifelse(
    !is.na(year) & first[, "month"] == last[, "month"], first[, "month"], NA_real_
  )
  cbind(year = year, month = month, day = rep(NA_real_, nrow(x)))
}

#' @keywords internal
#' @rdname parse_iso8601_helpers
recalc_md_from_yearday <- function(x) {
  ymd <- days_to_civil(civil_to_days(x[, "year"], 1) + x[, "yearday"] - 1)
  ymd[, c("month", "day"), drop = FALSE]
}

#' @keywords internal
#' @rdname parse_iso8601_helpers
recalc_ms_from_frac <- function(x) {
  of_hour <- is.na(x[, "min"])
  unit <- ifelse(of_hour, 3600, 60)

  # Seconds, rounded to the nanosecond.  The product carries a rounding error
  # (0.55 hours is 1980.0000000000002 seconds) that would show in the second
  # and, a little below a whole minute, lose that minute.
  secs <- cap_below(round(x[, "frac"] * unit, 9), unit)

  cbind(
    min = ifelse(of_hour, secs %/% 60, x[, "min"]),
    sec = ifelse(of_hour, round(secs %% 60, 9), secs)
  )
}
