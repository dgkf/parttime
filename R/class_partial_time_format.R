#' Format a parttime object
#'
#' @details
#' The text is for a reader: a space between the date and the time, seconds
#' truncated to the millisecond, and the UTC offset where it is known and is
#' not the assumed one (see [parttime_options]).  For text to store and read
#' back, use [as.character()][as.character.partial_time].
#'
#' A value with no time of day that is written with its offset is not read
#' back: a year, a month or a date such as `"2020+05:30"`, `"2020-03+05:30"` or
#' `"2020-03-04+00:00"`.  ISO 8601 has an offset only after a time, so
#' [as.parttime()] gives `NA` for that text, with its warning.
#'
#' @param x A `partial_time` object
#' @param ... Additional arguments passed to \link{format_field_matrix}
#' @param quote A `logical` indicating whether to add quotation marks around
#'   formatted objects
#'
#' @return A `character` vector representation of a `partial_time` vector
#'
#' @importFrom pillar style_na
#' @export
format.partial_time <- function(x, ..., quote = TRUE) {
  x_str <- vector("character", length(x))
  x_str[] <- pillar::style_na("NA")

  xna <- is.na(x)
  x_str[!xna] <- sprintf(
    if (quote) "\"%s\"" else "%s",
    format_field_matrix(vctrs::field(x[!xna], "pttm_mat"), ...))
  x_str
}


#' Format individual components of a parttime matrix
#'
#' @param x a parttime \code{matrix} to format
#' @param verbose a \code{logical} value indicating whether to include full
#'   timestamps, even if partially missing.
#' @param tz a \code{logical} value indicating whether to include the UTC
#'   offset of each element. By default, an offset is displayed where it is
#'   known and differs from the assumed offset (see [parttime_options]), so the
#'   text of an element does not depend on the other elements.  The two are
#'   compared in whole minutes, so an offset within half a minute of the
#'   assumed one is not displayed.
#' @param ... Ignored: the arguments `format.data.frame()` passes to every
#'   column, such as `digits` and `justify`.
#'
#' @keywords internal
#'
#' @importFrom pillar style_subtle style_na
#' @importFrom crayon col_substring
format_field_matrix <- function(x,
    verbose = getOption("parttime.print_verbose", FALSE),
    tz, ...) {

  tzcols <- .i(x, 2, "tzhour")

  x_omit <- FALSE
  if (!isTRUE(verbose)) {
    x_omit <- matrix(
      logical(),
      nrow = nrow(x),
      ncol = ncol(x),
      dimnames = dimnames(x)
    )

    x_omit[, tzcols] <- FALSE

    x_omit[, -tzcols] <- col(x[, -tzcols, drop = FALSE]) > apply(
      x[, -tzcols, drop = FALSE],
      1L,
      Position,
      f = Negate(is.na),
      right = TRUE
    )
  }

  x_str <- matrix(
    character(),
    nrow = nrow(x),
    ncol = ncol(x),
    dimnames = dimnames(x)
  )

  # date
  # ISO 8601 writes a year before 0000 as a sign and four digits: -0044.
  x_str[, "year"] <- paste0(
    ifelse(!is.na(x[, "year"]) & x[, "year"] < 0, "-", ""),
    format_field(abs(x[, "year"]), 4)
  )

  x_str[, "month"] <- paste0(
    pillar::style_subtle("-"),
    format_field(x[, "month"], 2, TRUE)
  )

  x_str[, "day"] <- paste0(
    pillar::style_subtle("-"),
    format_field(x[, "day"], 2, TRUE)
  )

  # time
  x_str[, "hour"] <- paste0(" ", format_field(x[, "hour"], 2, TRUE))

  x_str[, "min"] <- paste0(pillar::style_subtle(":"), format_field(x[, "min"], 2))

  # The milliseconds shown are truncated, not rounded: 59.9996 is in second 59
  # and prints as 59.999, where rounding would carry into a second that the
  # text cannot show.  The fraction is first rounded to the nanosecond, so that
  # 0.017 held in binary as 0.016999... keeps its millisecond.
  sec_whole <- x[, "sec"] %/% 1
  sec_milli <- pmin(floor(round((x[, "sec"] - sec_whole) * 1000, 6)), 999)
  x_str[, "sec"] <- paste0(
    pillar::style_subtle(":"),
    format_field(sec_whole, 2),
    ifelse(
      is.na(sec_milli) | sec_milli == 0,
      "",
      sprintf(".%03.f", sec_milli)
    )
  )

  # The offset of an element is written or left out on that element's own
  # value, never on the other elements, so the text of each reads back as it.
  i <- !is.na(x[, "tzhour"])

  if (missing(tz)) {
    # the rule `as.character()` follows, compared in whole minutes
    i <- tz_offset_is_written(x[, "tzhour"])
  } else {
    i <- i & tz
  }

  x_str[!i, "tzhour"] <- ""
  x_str[i, "tzhour"] <- format_offset(
    x[i, "tzhour"],
    sep = pillar::style_subtle(":")
  )

  x_str[x_omit] <- ""
  apply(x_str, 1, paste0, collapse = "")
}



#' Write a UTC offset as a sign, hours and minutes
#'
#' The hours and minutes are taken from the magnitude, because `%/%` and `%%`
#' round towards minus infinity: -5.5 gives -6 and 0.5.  The sign is then
#' written once.  It is read after rounding to whole minutes, so an offset that
#' prints as zero takes `+` whichever side of zero it is on.
#'
#' @param tzhour a numeric vector of known UTC offsets, in hours
#' @param sep the text between the hours and the minutes
#' @return A character vector such as `"+05:30"`
#' @noRd
format_offset <- function(tzhour, sep = ":") {
  tzsign <- ifelse(round(tzhour * 60) < 0, "-", "+")
  tzmin <- round(abs(tzhour) * 60)
  # `sprintf()` gives no text for no offsets, where `paste0()` gives `sep`
  sprintf(
    "%s%s%s%s",
    tzsign,
    format_field(tzmin %/% 60, 2, fmt = "%02.f"),
    sep,
    format_field(tzmin %% 60, 2, fmt = "%02.f")
  )
}



#' @importFrom pillar style_subtle style_na
format_field <- function(x, digits = 2, leading_optional = FALSE,
    fmt = if (leading_optional) "%.f" else sprintf("%%0%.f.f", digits)) {

  # A zero here was indistinguishable from a collected midnight or January
  # once `style_na()`'s colour was stripped or the value reached a file.  `?`
  # rather than `-`, which already delimits the date.
  ifelse(
    is.na(x),
    pillar::style_na(strrep("?", digits)),
    paste0(
      if (leading_optional)
        pillar::style_subtle(strrep("0", digits - nchar(x %|NA|% 0L))),
      sprintf(fmt, x)))
}
