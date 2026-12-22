#' Regular expression for CDISC-style datetime parsing
#'
#' @keywords internal
#'
re_cdisc_datetime <- paste0(
  "^\\s*",
  "(?<year>\\d{4}(?!\\d{2}\\b)|-)",
  "(?:",
    "(?<dash>-)",
    "(?:(?<month>0[1-9]|1[0-2]|-)",
      "(?:",
        "\\g{dash}",
        "(?<day>[12]\\d|0[1-9]|3[01]|-)",
      ")?",
    ")",
    # An hour of 24 is not read.  "T24:00" names midnight at the start of the
    # next day, which is not the date written beside it.
    "(?<time>T",
      "(?:",
        "(?:",
          "(?<hour>[01]\\d|2[0-3]|-)",
          "(?:",
            "(?<colon>:)",
            "(?<min>[0-5]\\d|-)",
          ")?",
        ")",
      ")",
      "(?:\\g{colon}",
        "(?<sec>",
          "[0-5]\\d",
          "(?<secfrac>\\.\\d+)?",
        "|",
          "-",
        ")",
      ")?",
      # an offset is written only after a time, with its minutes and a colon
      "(?<tz>",
        "Z",
      "|",
        "(?<tzpm>[\\+-])",
        "(?<tzhour>[01]\\d|2[0-3])",
        ":",
        "(?<tzmin>[0-5]\\d)",
      ")?",
    ")?",
  ")?$"
)

# Further considerations
# - Can dates be "missing-on-the-end"? Like 2022-07--T-
#   these are currently valid


#' Parse cdisc datetime strings as parttime matrix
#'
#' @param x A \code{character} vector of iso8601 datetime strings
#' @param warn A `logical`: whether to warn of a value that is parsed but that
#'   a partial time holds only in part, or handles only experimentally.
#'   `parse_iso8601_datetime()` warns of a week with no weekday, of which only
#'   the year is kept, and `parse_cdisc_datetime()` of an unknown component
#'   before a known one.  A value that cannot be parsed is reported by
#'   [as.parttime()] through `on.na`, whatever `warn` is.
#' @param ... Additional arguments unused
#'
#' @details
#' `parse_cdisc_datetime()` reads the form the SDTMIG gives for a `--DTC`
#' value, `YYYY-MM-DDThh:mm:ss(.n+)?(((+|-)hh:mm)|Z)?`.  A component that was
#' not collected is left off the end or, before a component that is known,
#' written as `-`.  A UTC offset is read only after a time, as an uppercase `Z`
#' or as a sign, hours and minutes with a colon (`+05:30`).  The time must
#' have a known component: an offset after a time that is unknown throughout
#' (`"2003-12-15T-Z"`) is not parsed.
#'
#' @return A matrix of capture fields discovered while parsing CDISC-style
#'   datetimes.
#'
#' @references
#'   [CDISC SDTMIG v3.4](https://www.cdisc.org/system/files/members/standard/foundational/SDTMIG_v3.4.pdf)
#'
#' @rdname parse_parttime
#' @export
#'
parse_cdisc_datetime <- function(x, warn = TRUE, ...) {
  m <- parse_to_parttime_matrix(x, regex = re_cdisc_datetime)
  tzhour <- captured_tz_offset(m)

  m <- m[, datetime_parts, drop = FALSE]
  m[m == "-"] <- ""
  storage.mode(m) <- "numeric"
  m[, "sec"] <- cap_below(m[, "sec"], 60)
  m[, "tzhour"] <- tzhour

  # an offset places a time against UTC, so there must be a time to place
  time_known <- !is.na(m[, c("hour", "min", "sec"), drop = FALSE])
  no_time <- !is.na(tzhour) & rowSums(time_known) == 0

  # judged before the assumed offset is filled in, so that the check reads the
  # text and not `parttime.assume_tz_offset`
  impossible <- no_time | is_impossible_datetime(m)
  m[impossible, ] <- NA
  m <- clean_parsed_parttime_matrix(m)

  # An unknown component with a known one somewhere after it has a known one
  # right after the last of its run.  The offset is not one of the run: it is
  # written or assumed whatever else is known.
  known <- !is.na(m[, setdiff(datetime_parts, "tzhour"), drop = FALSE])
  gap <- !known[, -ncol(known), drop = FALSE] & known[, -1, drop = FALSE]

  if (warn && any(gap)) {
    warning(
      "Missing-in-the-middle datetime handling is experimental. ",
      "Please report bugs as you encounter them with: \n\n",
      "   bug.report(package = 'parttime')",
      "\n"
    )
  }

  mark_impossible(m, impossible)
}
