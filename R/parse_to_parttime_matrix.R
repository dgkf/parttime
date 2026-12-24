#' Parse a character vector to create a matrix of datetime fields
#'
#' @details
#' A format regular expression should separate the components of a valid
#' datetime string, capturing strings which can be coerced to numeric values for
#' each of the seven datetime fields:
#'
#' `r paste(c("\\itemize{", sprintf("  \\item{\\code{%s}}", datetime_parts), "}"), collapse = "\n")`
#'
#' A pattern may name only some of the fields, and a field it does not name is
#' unknown.  So text that the default parser does not read, such as a month or
#' a day written with one digit, can be read with a pattern of your own; the
#' `format` argument of [as.parttime()] has an example.  Groups without a
#' name, and named groups that are not a field, are allowed and are not read.
#' A pattern that names none of the fields is an error of class
#' `parttime_invalid_argument`.
#'
#' @param dates character vector of dates to parse for iso8601 components
#' @param regex A regular expression used for parsing parttime strings. Defaults
#'   to a parser for the ISO8601 standard. Should include named capture groups
#'   for the datetime fields it reads. See Details for more information.
#'
#' @return A character matrix of capture fields provided by the provided regular
#'   expression
#'
#' @rdname parse_parttime
#' @export
#'
parse_to_parttime_matrix <- function(dates, regex = re_iso8601) {
  match <- regexpr(regex, as.character(dates), perl = TRUE)
  start <- attr(match, "capture.start")
  if (!any(datetime_parts %in% colnames(start))) {
    stop(errorCondition(
      paste0(
        "The regular expression must name at least one capture group for a ",
        "field, among ", spoken_list(datetime_parts, quote = TRUE),
        ", such as \"(?<year>\\d{4})\"."
      ),
      class = c("parttime_invalid_argument", "parttime_error"),
      call = NULL
    ))
  }
  matrix(
    substring(dates, start, start + attr(match, "capture.length") - 1),
    nrow = length(dates),
    # stated, because no text gives no cells to count the columns from
    ncol = ncol(start),
    dimnames = list(dates, colnames(start))
  )
}



clean_parsed_parttime_matrix <- function(m) {
  if (is.parttime(m)) {
    return(m)
  }

  if (!all(datetime_parts %in% colnames(m))) {
    m <- complete_parsed_parttime_matrix(m)
  }

  m <- m[, datetime_parts, drop = FALSE]
  storage.mode(m) <- "numeric"

  tzhour_na <- is.na(m[, "tzhour"])
  all_na <- apply(is.na(m), 1, all)

  if (any(tzhour_na)) {
    gmt_offset <- assumed_tz_offset()
    m[!all_na & tzhour_na, "tzhour"] <- gmt_offset / 60
  }

  m[, datetime_parts, drop = FALSE]
}



#' Read the UTC offset a pattern captured
#'
#' @param m a character matrix of captures with the columns `tz` (the offset
#'   as written), `tzpm` (its sign), `tzhour` and `tzmin`
#' @return The offset in hours, `NA` where the text states none.  A `Z` or a
#'   `z` is UTC.
#' @noRd
captured_tz_offset <- function(m) {
  sign <- ifelse(m[, "tzpm"] == "-", -1, 1)
  minutes <- as.numeric(m[, "tzmin"]) %|NA|% 0
  hours <- sign * (as.numeric(m[, "tzhour"]) + minutes / 60)
  hours[m[, "tz"] %in% c("Z", "z")] <- 0
  hours
}



#' Keep a value read from text below the unit it is a part of
#'
#' A fraction with more digits than a double holds is rounded up to the next
#' whole unit: the text `"59.99999999999999999"` is the number 60.  Such a
#' value is kept a nanosecond below the unit, so that seconds stay within
#' their minute.
#'
#' @param x a numeric vector, each value read from text that is below `unit`
#' @param unit the value `x` stays below, one for all of `x` or one for each
#' @return `x`, with each value that reached its unit a nanosecond below it
#' @noRd
cap_below <- function(x, unit) {
  unit <- rep_len(unit, length(x))
  reached <- which(x >= unit)
  x[reached] <- unit[reached] - 1e-9
  x
}



#' Find parsed values that name no real date-time
#'
#' A day is impossible when it is past the end of its month.  An unknown month
#' may be any, so it allows 31 days, and February of an unknown year allows 29.
#' A UTC offset is impossible outside -12:00 to +14:00, the range in use.
#'
#' @param x a matrix with the columns `year`, `month`, `day` and `tzhour`, as
#'   numbers or as the text a pattern captured, before an assumed offset is
#'   filled in: the offset judged is the one the text states
#' @return A logical vector, `TRUE` for the rows that name no real date-time
#' @noRd
is_impossible_datetime <- function(x) {
  x <- x[, c("year", "month", "day", "tzhour"), drop = FALSE]
  storage.mode(x) <- "numeric"

  last_day <- month_days(x)
  last_day[is.na(x[, "month"])] <- 31

  (!is.na(x[, "day"]) & x[, "day"] > last_day) |
    (!is.na(x[, "tzhour"]) & (x[, "tzhour"] < -12 | x[, "tzhour"] > 14))
}



# `parsed`, what a parser returns, marked with the rows of text it read and
# judged impossible, which it has made `NA`.  The casts from text report those
# with the class `parttime_impossible_date`, apart from the text no parser read
# (see report_unparsed()).
mark_impossible <- function(parsed, impossible) {
  attr(parsed, "impossible") <- unname(impossible)
  parsed
}

# Report through `on.na` the values of the text `x` that `res` holds as `NA`:
# as `parttime_week_resolution` the ISO 8601 weeks with no weekday whose days
# share no year, which parse_iso8601_datetime() marks in its attribute
# `unresolved_week`; as `parttime_impossible_date` those a parser read and
# judged impossible, which it marked (mark_impossible()) or returned with a
# known field that the cast then refused; and as `parttime_parse_failure` the
# rest
report_unparsed <- function(on.na, x, res, parsed_known, impossible = NULL,
                            unresolved_week = NULL) {
  if (!is.null(impossible) &&
      (!is.logical(impossible) || length(impossible) != length(x) || anyNA(impossible))) {
    stop(errorCondition(
      paste0(
        "The attribute `impossible` that `format` gave must be TRUE or FALSE ",
        "for each of the ", length(x), " values; it is ",
        if (is.logical(impossible)) paste0("of length ", length(impossible), if (anyNA(impossible)) " with NA") else class(impossible)[[1L]],
        "."
      ),
      class = c("parttime_invalid_argument", "parttime_error")
    ))
  }
  failed <- is.na(res) & !is.na(x)
  if (!any(failed)) return(invisible())
  if (is.null(impossible)) impossible <- FALSE
  if (is.null(unresolved_week)) unresolved_week <- FALSE
  week <- failed & unresolved_week
  if (any(week)) {
    report_na(
      on.na,
      parse_failure_message(
        x, res, week,
        "Week dates whose seven days share no year were made NA "
      ),
      "parttime_week_resolution"
    )
  }
  failed <- failed & !week
  read <- failed & (impossible | parsed_known)
  unread <- failed & !read
  if (any(read)) {
    stops <- identical(on.na, stop_user) || identical(on.na, stop)
    header <- if (stops) {
      "Values name no real date-time "
    } else {
      "Values that name no real date-time were made NA "
    }
    report_na(
      on.na, parse_failure_message(x, res, read, header), "parttime_impossible_date"
    )
  }
  if (any(unread)) {
    report_na(on.na, parse_failure_message(x, res, unread), "parttime_parse_failure")
  }
  invisible()
}

#' Format a message communicating parse failure information
#'
#' @param input The input provided to the parser
#' @param output The parttimes returned by the parser
#' @return A message communicating failure modes for NAs introduced into output
#'   that were not present in the input
#'
#' @keywords internal
#'
parse_failure_message <- function(input, output,
                                  mask_fail = is.na(output) & !is.na(input),
                                  header = "Values could not be parsed ") {
  styles <- sample_date_string_styles(input[mask_fail])

  n <- sum(mask_fail)
  perc <- n / length(input) * 100

  paste0(
    wrap(
      header,
      sprintf("(%.f of %.f (%.1f%%)). ", n, length(input), perc),
      "Examples of unique failing formats:"
    ),
    "\n\n",
    wrap_vec(indent = 4L, c(
      paste0("'", head(input[mask_fail][styles], 10), "'"),
      if (length(styles) > 10) "..."
    )),
    "\n"
  )
}



#' Find unique forms of inputs
#'
#' @param x A `character` vector of datetime strings
#' @return The indices of the first instance of unique datatime formats
#'
#' @examples
#' x <- c("2022", "T02:01", "2023", "Y1970", "2021-01", "2024-12")
#' x[parttime:::sample_date_string_styles(x)]
#'
#' @keywords internal
#'
sample_date_string_styles <- function(x) {
  fingerprints <- gsub("\\d", " ", trimws(x))
  which(!duplicated(fingerprints))
}



#' Find unique forms of missingness
#'
#' @param x A `partial_time` vector
#' @return The indices of the first instance of unique forms of missingness
#'
#' @examples
#' x <- as.parttime(c("2022", "2023", "2021-01", "2024-12"))
#' x[parttime:::sample_partial_styles(x)]
#'
#' @keywords internal
#'
sample_partial_styles <- function(x) {
  weights <- 2 ^ seq(0, ncol(vctrs::field(x, "pttm_mat")) - 1)
  fingerprints <- is.na(vctrs::field(x, "pttm_mat")) %*% weights
  which(!duplicated(fingerprints))
}



complete_parsed_parttime_matrix <- function(match_m) {
  # add in any missing columns if needed
  needs_cols <- setdiff(datetime_parts, colnames(match_m))
  if (length(needs_cols) > 0L) {
    extra_cols <- matrix(
      NA_character_,
      nrow = nrow(match_m),
      ncol = length(needs_cols),
      dimnames = list(c(), needs_cols)
    )

    match_m <- cbind(match_m, extra_cols)
  }

  # a group without a name has the column name "", which cannot be selected
  cols <- c(datetime_parts, setdiff(colnames(match_m), c(datetime_parts, "")))
  match_m[, cols, drop = FALSE]
}
