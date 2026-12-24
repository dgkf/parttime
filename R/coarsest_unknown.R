#' The coarsest field of a partial time that is unknown
#'
#' For each value, the coarsest of its date and time fields that is not known,
#' which is the field an imputation starts filling from.  The UTC offset is not
#' one of these fields.
#'
#' @param x A `partial_time` vector.  A `timespan` has two such values, so it
#'   is an error of class `parttime_timespan_unsupported`; use [start()] or
#'   [end()].  Anything else is an error of class `parttime_invalid_argument`.
#'
#' @return A character vector with one element for each value of `x`: one of
#'   `"year"`, `"month"`, `"day"`, `"hour"`, `"minute"` and `"second"`, or
#'   `NA` where every field is known.  A missing value also gives `NA`; use
#'   [is.na()] to tell the two apart.
#'
#' @examples
#' x <- as.parttime(c("2019", "2019-03-04", "2019-03-04T10:30:15", NA))
#' coarsest_unknown(x)
#'
#' # The CDISC date and time imputation flags (--DTF, --TMF) of a value that
#' # imputation completes: the date flag says which date field the imputation
#' # started from, and the time flag which time field, or "H" where a date
#' # field was imputed, so that the whole time of day was too.
#' level <- coarsest_unknown(x)
#' dtf <- c(year = "Y", month = "M", day = "D")[level]
#' tmf <- c(year = "H", month = "H", day = "H", hour = "H", minute = "M",
#'          second = "S")[level]
#' data.frame(value = format(x), DTF = unname(dtf), TMF = unname(tmf))
#'
#' @export
coarsest_unknown <- function(x) {
  if (is_timespan(x)) stop_timespan_unsupported("coarsest_unknown")
  if (!is_partial_time(x)) {
    stop(errorCondition(
      paste0(
        "`x` must be a partial_time; it is ", class(x)[[1L]], ". ",
        "Convert it with as.parttime() first."
      ),
      class = c("parttime_invalid_argument", "parttime_error")
    ))
  }

  m <- vctrs::field(x, "pttm_mat")[, setdiff(datetime_parts, "tzhour"), drop = FALSE]
  unknown <- is.na(m)
  first <- max.col(unknown, ties.method = "first")
  out <- field_long_names[first]
  out[rowSums(unknown) == 0L | is.na(x)] <- NA_character_
  unname(out)
}

# The names that users see for the date and time fields, in order
field_long_names <- c("year", "month", "day", "hour", "minute", "second")
