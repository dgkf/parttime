#' Cast an object to a timespan
#'
#' @details
#' What `x` becomes depends on its class:
#'
#' * Text is read by `format`. Text that `format` cannot read becomes a missing
#'   timespan and is reported as `on.na` says, by default with a warning. That
#'   includes an interval written with a solidus, such as
#'   `"2003-12-15T10:00/2003-12-15T10:30"`, which the default `format` does not
#'   read.
#' * A `partial_time` becomes the span of the times it can denote: `"2019"`
#'   runs from the start of 2019 to the start of 2020.
#' * A `Date` or a date-time (`POSIXct`, `POSIXlt`) is cast as [as.parttime()]
#'   casts it and then treated as a `partial_time`, so a `Date` is the whole of
#'   its day.
#' * A missing value of any type becomes a missing timespan.
#' * A `timespan` is returned as it is.
#' * A numeric array is taken as the internal representation that [timespan()]
#'   describes.
#'
#' Any other value is an error.
#'
#' @param x an object to cast
#' @param ... Additional arguments passed to the cast for the class of `x`. For
#'   a character `x` they are passed on to `format`.  The default `format`
#'   takes `expanded_years`: with `expanded_years = TRUE` it also reads a year
#'   below 0000 or above 9999 written with a sign and five or six digits, such
#'   as `"+10000"`, the end of the timespan of the year 9999.  See
#'   [parse_iso8601_datetime()].
#' @param format a `function` used to read a character `x`. It accepts a
#'   character vector and returns the timespans it denotes, either as a
#'   `timespan` vector or as the array that [timespan()] describes. The default
#'   reads ISO 8601 date-times.
#' @inheritParams as.parttime
#'
#' @return A `timespan` object. See the Details section of \link{timespan}
#'   for more information.
#'
#' @examples
#' as.timespan(c("2019", "2019-03-04", NA))
#' as.timespan(as.parttime("2019-03-04T10:30"))
#'
#' # text that cannot be read is missing, with a warning unless `on.na` says
#' # otherwise
#' as.timespan(c("2019", "sometime in 2019"), on.na = "suppress")
#'
#' @export
as.timespan <- function(
    x, ...,
    format = parse_iso8601_datetime_as_timespan, on.na = "warning") {
  as_error_classes()
  UseMethod("as.timespan")
}



#' @export
as.timespan.default <- function(x, ...) {
  # The casts are called directly, as `as.parttime()` calls its own:
  # `vctrs::vec_cast()` accepts no further argument such as `format`, and it
  # answers a logical `NA` itself, without calling a cast.
  vec_cast.timespan(x, structure(0L, class = "timespan"), ...)
}



#' Cast to timespan object
#'
#' @inheritParams vctrs::vec_cast
#' @return A `timespan` vector
#'
#' @method vec_cast timespan
#' @exportS3Method vec_cast timespan
#'
vec_cast.timespan <- function(x, to, ...) {
  if (is_timespan(x)) {
    return(x)
  }
  UseMethod("vec_cast.timespan")
}



#' Default handler for casting to a timespan
#'
#' @inheritParams vctrs::vec_cast
#' @inherit vec_cast.timespan return
#'
#' @importFrom vctrs stop_incompatible_cast vec_recycle
#' @exportS3Method vec_cast.timespan default
#'
vec_cast.timespan.default <- function(x, to, ...) {
  # Only missing values convert: `is.na()` of a list is TRUE for an element
  # that is NA, which says nothing of what the list holds.
  if (!is.null(x) && !(is.atomic(x) && all(is.na(x)))) {
    vctrs::stop_incompatible_cast(x, to, x_arg = "x", to_arg = "to")
  }
  vctrs::vec_recycle(timespan(NA, NA), size = length(x))
}



#' Cast text to a timespan
#'
#' @inheritParams vctrs::vec_cast
#' @inheritParams as.timespan
#' @inherit vec_cast.timespan return
#'
#' @exportS3Method vec_cast.timespan character
#'
vec_cast.timespan.character <- function(
    x, to, ...,
    format = parse_iso8601_datetime_as_timespan, on.na = "warning") {
  on.na <- on_na_handler(on.na)

  if (!is.function(format)) {
    stop("`format` must be a function that reads text as timespans.")
  }

  # `format` is not asked to read an input with no elements
  if (length(x) < 1L) {
    return(vec_cast.timespan.default(x, to))
  }

  parsed <- format(x, ...)
  impossible <- attr(parsed, "impossible")
  attr(parsed, "impossible") <- NULL
  res <- vec_cast.timespan(parsed, to)
  if (length(res) != length(x)) {
    stop(
      "`format` returned ", length(res), " timespans for ", length(x),
      " values."
    )
  }

  report_unparsed(on.na, x, res, FALSE, impossible)

  res
}



#' Cast partial time to timespan, representing uncertainty as a range
#'
#' @inheritParams vctrs::vec_cast
#' @inherit vec_cast.timespan return
#'
#' @exportS3Method vec_cast.timespan partial_time
vec_cast.timespan.partial_time <- function(x, to, ...) {
  # A value known to the second names its own latest time, so its span ends
  # on that time rather than before it.  The span is built unchecked:
  # `timespan()` compares its end with its start, and a comparison casts both
  # to timespans through here.
  # A value whose year is unknown can be in any year, so the end written for
  # it stands for no bound.
  new_timespan(
    x,
    minimally_increment(x),
    inclusive = cbind(
      rep_len(TRUE, length(x)),
      !is.na(vctrs::field(x, "pttm_mat")[, "sec"])
    ),
    open_end = is.na(vctrs::field(x, "pttm_mat")[, "year"]) & !is.na(x)
  )
}



#' Cast a Date or a date-time to a timespan
#'
#' The value is cast to a `partial_time`, as [as.parttime()] does, and then to
#' the span of the times that denotes: a `Date` is the whole of its day, and a
#' date-time is the one time it names.
#'
#' @inheritParams vctrs::vec_cast
#' @param ... Additional arguments passed to the cast to a `partial_time`, such
#'   as `missing_day`; see [vec_cast.partial_time.Date()] and
#'   [vec_cast.partial_time.POSIXt()].
#' @inherit vec_cast.timespan return
#'
#' @examples
#' as.timespan(as.Date("2019-03-04"))
#' as.timespan(as.POSIXct("2019-03-04 10:30:15", tz = "UTC"))
#'
#' # a date collected only to the month
#' as.timespan(as.Date("2019-03-01"), missing_day = TRUE)
#'
#' @exportS3Method vec_cast.timespan Date
vec_cast.timespan.Date <- function(x, to, ...) {
  vec_cast.timespan.partial_time(as.parttime(x, ...), to)
}



# One method for each date-time class, not one for `POSIXt`: `vctrs::vec_cast()`
# looks a cast up by the first class of `x` and does not follow inheritance.

#' @rdname vec_cast.timespan.Date
#' @exportS3Method vec_cast.timespan POSIXct
vec_cast.timespan.POSIXct <- vec_cast.timespan.Date



#' @rdname vec_cast.timespan.Date
#' @exportS3Method vec_cast.timespan POSIXlt
vec_cast.timespan.POSIXlt <- vec_cast.timespan.Date



#' Cast an array to a timespan
#'
#' The array is the internal representation that [timespan()] describes: one
#' row for each timespan, the columns of a `partial_time` followed by
#' `inclusive`, and the two slices `lb` and `ub`. No end of it is open (see [timespan()]). Any other number is refused,
#' unless every value is missing, which gives missing timespans.
#'
#' @inheritParams vctrs::vec_cast
#' @inherit vec_cast.timespan return
#'
#' @exportS3Method vec_cast.timespan numeric
vec_cast.timespan.numeric <- function(x, to, ...) {
  if (!is_timespan_array(x)) {
    return(vec_cast.timespan.default(x, to, ...))
  }

  build_timespan(x)
}



# whether `x` has the dimensions and names of the array inside a timespan
is_timespan_array <- function(x) {
  length(dim(x)) == 3L &&
    identical(dimnames(x)[[2L]], c(datetime_parts, "inclusive")) &&
    identical(dimnames(x)[[3L]], c("lb", "ub"))
}



#' Cast an array to a timespan
#'
#' @inheritParams vctrs::vec_cast
#' @inherit vec_cast.timespan return
#'
#' @exportS3Method vec_cast.timespan double
vec_cast.timespan.double <- vec_cast.timespan.numeric
