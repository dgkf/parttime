#' Format a parttime object
#'
#' @param x A `partial_time` object
#' @param ... Not used.  Arguments that [format()] takes for other types, such
#'   as the `justify`, `digits` and `na.encode` that a `data.frame` passes on
#'   when it is formatted or printed, are accepted and ignored.
#' @param quote A `logical` indicating whether to add quotation marks around
#'   formatted objects
#' @inheritParams format_field_matrix
#'
#' @return A `character` vector representation of a `partial_time` vector
#'
#' @importFrom pillar style_na
#' @export
format.partial_time <- function(x, ..., quote = TRUE,
    verbose = getOption("parttime.print_verbose", FALSE), tz) {
  x_str <- vector("character", length(x))
  x_str[] <- pillar::style_na("NA")

  xna <- is.na(x)
  x_str[!xna] <- sprintf(
    if (quote) "\"%s\"" else "%s",
    format_field_matrix(
      vctrs::field(x[!xna], "pttm_mat"),
      verbose = verbose,
      tz = tz
    )
  )
  x_str
}


#' Format individual components of a parttime matrix
#'
#' @param x a parttime \code{matrix} to format
#' @param verbose a \code{logical} value indicating whether to include full
#'   timestamps, even if partially missing.
#' @param tz a \code{logical} value indicating whether to include timezone
#'   information. By default, will only display time zones if they are not
#'   missing and not equal to the assumed timezone option.
#'
#' @keywords internal
#'
#' @importFrom pillar style_subtle style_na
#' @importFrom crayon col_substring
format_field_matrix <- function(x,
    verbose = getOption("parttime.print_verbose", FALSE),
    tz) {

  x <- round_seconds(x)
  tzcols <- .i(x, 2, "tzhour")
  tzs <- tz_consensus(x)

  x_omit <- FALSE
  if (!isTRUE(verbose)) {
    x_omit <- matrix(
      logical(),
      nrow = nrow(x),
      ncol = ncol(x),
      dimnames = dimnames(x)
    )

    if (missing(tz) || !tz) {
      x_omit[, tzcols] <- all(is.na(x[, tzcols])) | all(x[, tzcols] == 0)
    }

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
  x_str[, "year"] <- format_field(x[, "year"], 4)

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

  x_str[, "sec"] <- paste0(
    pillar::style_subtle(":"),
    format_field(x[, "sec"] %/% 1, 2),
    ifelse(
      is.na(x[,"sec"]) | (r <- round(x[, "sec"] %% 1, 3)) == 0,
      "",
      substring(format_field(r, fmt = "%.3f"), 2)
    )
  )

  # optional timezone (timespan/duration have no tz elements)
  if ("tzhour" %in% colnames(x_str)) {
    if ((!missing(tz) && tz) || identical(tzs, FALSE)) {
      i <- !is.na(x[, "tzhour"])

      if (missing(tz)) {
        assumed_tz <- assumed_tz_offset()
        if (!is.na(assumed_tz)) {
          i <- i & (x[, "tzhour"] * 60) != assumed_tz
        }
      } else {
        i <- i & tz
      }

      x_str[!i, "tzhour"] <- ""
      # The hours and minutes are taken from the magnitude, because `%/%` and
      # `%%` round towards minus infinity: -5.5 gives -6 and 0.5.  The sign is
      # then written once.  It is read after rounding to whole minutes, so an
      # offset that prints as zero takes `+` whichever side of zero it is on.
      tzsign <- ifelse(round(x[i, "tzhour"] * 60) < 0, "-", "+")
      tzmin <- round(abs(x[i, "tzhour"]) * 60)
      x_str[i, "tzhour"] <- paste0(
        tzsign,
        format_field(tzmin %/% 60, 2, fmt = "%02.f"),
        pillar::style_subtle(":"),
        format_field(tzmin %% 60, 2, fmt = "%02.f")
      )

    } else {
      x_str[, "tzhour"] <- ""
    }
  }

  x_str[x_omit] <- ""
  apply(x_str, 1, paste0, collapse = "")
}



#' Round the seconds of a fields matrix to the millisecond
#'
#' Text gives the seconds to the millisecond.  A second that rounds up to 60 is
#' carried into the fields above with [reflow_fields()], as reading
#' `"10:30:60.000"` with [strptime()] gives 10:31:00, so 59.9999 seconds past
#' 10:30 is written as 10:31:00.000 wherever it is written.  The whole and the
#' fraction of a rounded second can then be written apart, which leaves the
#' whole part unrounded: 0.9996 seconds is "01" and ".000", not "00".
#'
#' @param x a fields matrix of a `partial_time`
#'
#' @return `x`, with its seconds rounded and any whole minute they make carried
#'
#' @keywords internal
round_seconds <- function(x) {
  x[, "sec"] <- round(x[, "sec"], 3)
  carry <- which(x[, "sec"] >= 60)
  if (length(carry)) {
    x[carry, ] <- reflow_fields(x[carry, , drop = FALSE])
  }
  x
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
