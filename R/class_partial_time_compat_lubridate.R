#' @importFrom lubridate as.interval
methods::setGeneric("as.interval", lubridate::as.interval)

#' Wrapper for lubridate as.interval
#'
#' @inheritParams lubridate::as.interval
#'
#' @return A `timespan` vector: for each element, the span of time it can
#'   denote, as [as.timespan()] gives
#'
#' @importFrom methods setMethod signature
#' @importFrom lubridate as.interval
#' @export
methods::setMethod(
  "as.interval",
  methods::signature("partial_time"),
  function(x, ...) {
    vctrs::vec_cast(x, structure(0L, class = "timespan"))
  }
)



get_field <- function(x, field) {
  vctrs::field(x, "pttm_mat")[, field]
}

set_field <- function(x, field, value) {
  fmat <- vctrs::field(x, "pttm_mat")
  fmat[, field] <- field_value(value, field, nrow(fmat))
  fmat <- reflow_fields(fmat)
  # Assigning the offset itself keeps it, even on a value with no date or
  # time field; emptying the last date or time field clears the offset.
  if (field != "tzhour") {
    fmat <- clear_empty_tz(fmat)
  }
  vctrs::field(x, "pttm_mat") <- fmat
  x
}

# `value` as `size` numbers to store in `field`.  As for lubridate's setters,
# only the seconds may have a fraction; the offset is stored in hours, so it
# may have one as well.
field_value <- function(value, field, size) {
  check_numeric_field(value, "value")
  value <- as.double(value)
  if (any(is.infinite(value) | is.nan(value))) {
    stop("`value` must be finite or NA.")
  }
  if (!field %in% c("sec", "tzhour") && any(value %% 1 != 0, na.rm = TRUE)) {
    stop("`value` must be a whole number for every field but the seconds.")
  }
  vctrs::vec_recycle(value, size, x_arg = "value")
}

# The getter of `field`, as the accessor `name`.  The generics take `...` for
# lubridate's arguments, such as `label` of `month()`, which a partial_time
# has no use for, so one given for a partial_time is an error.
gen_get_field_fn <- function(field, name = field) {
  f <- function(x, ...) {}
  body(f) <- bquote({
    assert_no_dots(.(name), ...)
    get_field(x, .(field))
  })
  environment(f) <- parent.env(environment())
  f
}

assert_no_dots <- function(fn, ...) {
  if (...length() > 0L) {
    stop(errorCondition(
      paste0(
        "`", fn, "()` takes no argument but `x` for a partial_time; ",
        "arguments such as `label` are for lubridate's dates and date-times."
      ),
      class = c("parttime_invalid_argument", "parttime_error")
    ))
  }
  invisible()
}

stop_timespan_unsupported <- function(fn) {
  stop(errorCondition(
    paste0(
      "`", fn, "()` has no method for a timespan; use `start()` or `end()` ",
      "for the partial time at either end."
    ),
    class = c("parttime_timespan_unsupported", "parttime_error")
  ))
}

gen_set_field_fn <- function(field) {
  f <- function(x, value) {}
  body(f) <- bquote(set_field(x, .(field), value))
  environment(f) <- parent.env(environment())
  f
}



#' Datetime component access and assignment functions
#'
#' @description
#' Read or replace one field of every element of a `partial_time`: the year,
#' the month, the day of the month (`mday()` and `day()` are the same), the
#' hour, the minute, the second, or the UTC offset (`tz()`).
#'
#' @details
#' A value assigned outside the range of its field carries over into the fields
#' above it, as it does in lubridate and in `x[, "month"] <- 13`: month 13 is
#' January of the next year, day 0 is the last day of the month before, and
#' hour -1 is 23:00 of the day before.  A carry of any length is exact, so day
#' 70 of January is the 11th of March.
#'
#' A value within the range of its field changes no other field, as long as the
#' result is a date that exists.  Where it is not, the day counts on into the
#' next month: assigning month 2 to the 31st of January gives the 3rd of March
#' (the 2nd in a leap year).  Assigning `NA` makes the field unknown and
#' changes no other field.
#'
#' An unknown field absorbs what is carried into it: it stays unknown, nothing
#' is carried on from it, and the known fields keep their own remainder.
#' Assigning hour 25 to a value with an unknown day gives hour 1 and leaves the
#' day unknown.  A day is carried only into a month that is known: with the
#' month unknown, a day outside 1 to 31 becomes unknown.  With the month known
#' and the year unknown, the day is carried where the result is the same in
#' every year, and becomes unknown where it depends on the length of February.
#'
#' The value assigned must be numeric or `NA`, and of length one or the length
#' of `x`.  For the year, month, day, hour and minute it must be a whole
#' number; the second may have a fraction.  A value that cannot be carried
#' exactly is an error: one beyond `2^52` (about 4.5e15) in size, or one that
#' leads to a count of days from 1970-01-01 beyond `2^52`.
#'
#' `tz()` gives the UTC offset in whole minutes, such as 330 for +05:30, and
#' `NA` where no offset is known.  This differs from `lubridate::tz()`, which
#' gives the name of a time zone; a `partial_time` records an offset and no
#' zone.  `tz(x) <- value` likewise takes minutes, which may have a fraction,
#' and stops for a time zone name.  The size of the offset is not checked, as
#' for the option `parttime.assume_tz_offset` (see [parttime_options]).  The
#' assignment replaces the offset and leaves the date and the time of day as
#' they are, so the value then denotes another instant.
#'
#' Any other object, such as a `Date` or a `POSIXct`, is passed to the
#' lubridate function of the same name, so `year(Sys.Date())` and
#' `tz(x) <- "UTC"` work as in lubridate whichever of the two packages was
#' attached last.  A timespan has no accessors, to read or to replace a field:
#' they stop with an error of class `parttime_timespan_unsupported`.
#'
#' @note
#' Care is taken to make these functions as compatible as possible with similar
#' datetime packages. However, some functions may be masked and cause errors
#' using their masking functions.
#'
#' @param x A time-like object to access or assign to
#' @param value For assignment, a value to assign
#' @param ... For an object other than a `partial_time`, passed to the
#'   lubridate function of the same name, such as the `label` argument of
#'   [lubridate::month()].  A `partial_time` takes none: any is an error of
#'   class `parttime_invalid_argument`.
#'
#' @return The numeric vector associated with the accessor field.  A
#'   replacement gives `x` with the field replaced.
#'
#' @examples
#' x <- as.parttime(c("2019-01-31T10:20:30", "2019-06"))
#' month(x)
#' tz(x)
#'
#' month(x) <- 13
#' x
#'
#' day(x) <- NA
#' x
#'
#' @name parttime_access_and_assign
#' @aliases year<-,timespan-method month<-,timespan-method
#' @aliases day<-,timespan-method hour<-,timespan-method
#' @aliases minute<-,timespan-method second<-,timespan-method
#' @rdname parttime_access_and_assign
#'
#' @export
year <- function(x, ...) UseMethod("year")

#' @rdname parttime_access_and_assign
#' @export
`year<-` <- function(x, value) UseMethod("year<-")

#' @rdname parttime_access_and_assign
#' @export
month <- function(x, ...) UseMethod("month")

#' @rdname parttime_access_and_assign
#' @export
`month<-` <- function(x, value) UseMethod("month<-")

#' @rdname parttime_access_and_assign
#' @export
mday <- function(x, ...) UseMethod("mday")

#' @rdname parttime_access_and_assign
#' @export
`mday<-` <- function(x, value) UseMethod("mday<-")

#' @rdname parttime_access_and_assign
#' @export
day <- mday

#' @rdname parttime_access_and_assign
#' @export
`day<-` <- `mday<-`

#' @rdname parttime_access_and_assign
#' @export
hour <- function(x, ...) UseMethod("hour")

#' @rdname parttime_access_and_assign
#' @export
`hour<-` <- function(x, value) UseMethod("hour<-")

#' @rdname parttime_access_and_assign
#' @export
minute <- function(x, ...) UseMethod("minute")

#' @rdname parttime_access_and_assign
#' @export
`minute<-` <- function(x, value) UseMethod("minute<-")

#' @rdname parttime_access_and_assign
#' @export
second <- function(x, ...) UseMethod("second")

#' @rdname parttime_access_and_assign
#' @export
`second<-` <- function(x, value) UseMethod("second<-")

#' @rdname parttime_access_and_assign
#' @export
tz <- function(x, ...) UseMethod("tz")

#' @rdname parttime_access_and_assign
#' @export
`tz<-` <- function(x, value) UseMethod("tz<-")



# Objects other than a partial_time go to lubridate, whose functions these
# generics mask once parttime is attached after it.  The replacement functions
# for the year, month, day, hour, minute and second are S4 generics extended
# from lubridate's, so they reach lubridate's methods without a default here.
#
# `UseMethod()` looks for a method first where its generic was called from, so
# a call to `lubridate::year()` made here would find `year.default()` below
# again and recurse.  The call is made from lubridate's namespace instead.
# A timespan has no single year or hour to give, and lubridate would answer
# for it with a warning and a wrong value, so it stops here.
lubridate_call <- function(fn, x, ...) {
  if (is_timespan(x)) stop_timespan_unsupported(fn)
  do.call(
    getExportedValue("lubridate", fn),
    list(x, ...),
    envir = asNamespace("lubridate")
  )
}

#' @export
year.default <- function(x, ...) lubridate_call("year", x, ...)

#' @export
month.default <- function(x, ...) lubridate_call("month", x, ...)

#' @export
mday.default <- function(x, ...) lubridate_call("mday", x, ...)

#' @export
hour.default <- function(x, ...) lubridate_call("hour", x, ...)

#' @export
minute.default <- function(x, ...) lubridate_call("minute", x, ...)

#' @export
second.default <- function(x, ...) lubridate_call("second", x, ...)

#' @export
tz.default <- function(x, ...) lubridate_call("tz", x, ...)

#' @export
`mday<-.default` <- function(x, value) {
  lubridate_call("mday<-", x, value = value)
}

#' @export
`tz<-.default` <- function(x, value) {
  lubridate_call("tz<-", x, value = value)
}



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::year,partial_time)
#' @export
year.partial_time <- gen_get_field_fn("year")

#' @rdname parttime_access_and_assign
#' @usage \method{year}{partial_time}(x) <- value
#' @method year<- partial_time
#' @export
`year<-.partial_time` <- gen_set_field_fn("year")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate year<-
#' @export
methods::setMethod(
  "year<-",
  methods::signature("partial_time"),
  gen_set_field_fn("year")
)



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::month,partial_time)
#' @export
month.partial_time <- gen_get_field_fn("month")

#' @rdname parttime_access_and_assign
#' @usage \method{month}{partial_time}(x) <- value
#' @method month<- partial_time
#' @export
`month<-.partial_time` <- gen_set_field_fn("month")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate month<-
#' @export
methods::setMethod(
  "month<-",
  methods::signature("partial_time"),
  gen_set_field_fn("month")
)



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::mday,partial_time)
#' @export
mday.partial_time <- gen_get_field_fn("day", "mday")

#' @rdname parttime_access_and_assign
#' @usage \method{mday}{partial_time}(x) <- value
#' @export
`mday<-.partial_time` <- gen_set_field_fn("day")

#' @rdname parttime_access_and_assign
#' @usage \method{day}{partial_time}(x) <- value
#' @method day<- partial_time
#' @export
`day<-.partial_time` <- gen_set_field_fn("day")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate day<-
#' @export
methods::setMethod(
  "day<-",
  methods::signature("partial_time"),
  gen_set_field_fn("day")
)



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::hour,partial_time)
#' @export
hour.partial_time <- gen_get_field_fn("hour")

#' @rdname parttime_access_and_assign
#' @usage \method{hour}{partial_time}(x) <- value
#' @method hour<- partial_time
#' @export
`hour<-.partial_time` <- gen_set_field_fn("hour")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate hour<-
#' @export
methods::setMethod(
  "hour<-",
  methods::signature("partial_time"),
  gen_set_field_fn("hour")
)



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::minute,partial_time)
#' @export
minute.partial_time <- gen_get_field_fn("min", "minute")

#' @rdname parttime_access_and_assign
#' @usage \method{minute}{partial_time}(x) <- value
#' @method minute<- partial_time
#' @export
`minute<-.partial_time` <- gen_set_field_fn("min")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate minute<-
#' @export
methods::setMethod(
  "minute<-",
  methods::signature("partial_time"),
  gen_set_field_fn("min")
)



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::second,partial_time)
#' @export
second.partial_time <- gen_get_field_fn("sec", "second")

#' @rdname parttime_access_and_assign
#' @usage \method{second}{partial_time}(x) <- value
#' @method second<- partial_time
#' @export
`second<-.partial_time` <- gen_set_field_fn("sec")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate second<-
#' @export
methods::setMethod(
  "second<-",
  methods::signature("partial_time"),
  gen_set_field_fn("sec")
)



## tz<- will currently get masked by non S3 lubridate alternative

#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::tz,partial_time)
#' @export
tz.partial_time <- function(x, ...) {
  assert_no_dots("tz", ...)
  offset_minutes(get_field(x, "tzhour"))
}

#' @rdname parttime_access_and_assign
#' @usage \method{tz}{partial_time}(x) <- value
#' @export
`tz<-.partial_time` <- function(x, value) {
  if (is.character(value)) {
    stop(errorCondition(
      paste0(
        "`tz(x) <- value` takes a UTC offset in minutes, such as 330 for ",
        "+05:30. A time zone name or an offset as text is not supported."
      ),
      class = c("parttime_invalid_argument", "parttime_error"),
      call = NULL
    ))
  }
  set_field(x, "tzhour", field_value(value, "tzhour", length(x)) / 60)
}



## Extending lubridate style `+` and `-` with Period

# The fields of a lubridate Period as a matrix with the column names of the
# date and time fields of `pttm_mat`.  lubridate counts a period as missing
# when any field of it is, so every field of such a row is NA.
period_fields <- function(per) {
  out <- cbind(
    year = lubridate::year(per),
    month = lubridate::month(per),
    day = lubridate::day(per),
    hour = lubridate::hour(per),
    min = lubridate::minute(per),
    sec = lubridate::second(per)
  )
  if (any(is.infinite(out))) {
    stop("A period added to a partial_time must be finite.")
  }
  out[is.na(per), ] <- NA
  out
}

# `x` with each field of the period `per` added to it (`sign = 1`) or taken
# from it (`sign = -1`), after recycling the two to a common length
add_period <- function(x, per, sign = 1) {
  i <- vctrs::vec_recycle_common(
    partial_time = seq_along(x),
    period = seq_along(per)
  )
  x <- x[i$partial_time]
  added <- period_fields(per)[i$period, , drop = FALSE]

  fmat <- vctrs::field(x, "pttm_mat")
  fmat[, colnames(added)] <- fmat[, colnames(added)] + sign * added
  # A missing period, or a day carried out of an unknown month, can leave a
  # row with no date or time field, which then carries no offset either.
  vctrs::field(x, "pttm_mat") <- clear_empty_tz(reflow_fields(fmat))
  x
}

#' Add a lubridate Period to a partial_time, or subtract one
#'
#' `x + period`, `period + x` and `x - period` add each field of the period to
#' the same field of the value, or take it away: the years to the year, the
#' months to the month, and so on down to the seconds.  The UTC offset is
#' kept.
#'
#' @details
#' A field of the value that is unknown stays unknown, and nothing is carried
#' out of it: what the period holds for that field is dropped.  Adding a day to
#' `"2019-06"` gives `"2019-06"`, and so does adding forty days.
#'
#' A sum outside the range of its field carries over into the fields above, as
#' it does for the replacement accessors (see [parttime_access_and_assign]):
#' the 31st of December plus one day is the 1st of January, and a carry of any
#' length is exact.  A day past the end of its month counts on into the next,
#' so the 31st of January plus one month is the 3rd of March (the 2nd in a leap
#' year); lubridate gives `NA` for that sum.  An unknown field absorbs what is
#' carried into it, as described there: 30 hours added to 10:00 of an unknown
#' day give 16:00 of an unknown day.
#'
#' The value and the period are recycled to a common length: either may have
#' length one, and otherwise the lengths must be the same.  A missing period
#' gives a missing value.  `period - x` is not defined and is an error.
#'
#' @param e1,e2 A `partial_time` and a lubridate `Period`.  For `+` they may be
#'   in either order; for `-` the `partial_time` comes first.
#'
#' @return A `partial_time` of the common length of `e1` and `e2`.
#'
#' @examples
#' x <- as.parttime(c("2019-12-31T23:30", "2019-06", NA))
#'
#' x + lubridate::days(1)
#' lubridate::minutes(45) + x
#' x - lubridate::period(month = 1:3)
#'
#' @export
methods::setMethod(
  "+",
  methods::signature("partial_time", "Period"),
  function(e1, e2) add_period(e1, e2)
)

#' @rdname plus-partial_time-Period-method
#' @export
methods::setMethod(
  "+",
  methods::signature("Period", "partial_time"),
  function(e1, e2) add_period(e2, e1)
)

#' @rdname plus-partial_time-Period-method
#' @export
methods::setMethod(
  "-",
  methods::signature("partial_time", "Period"),
  function(e1, e2) add_period(e1, e2, sign = -1)
)
