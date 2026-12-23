# Impute a partial time object with a timestamp or specific fields

Impute a partial time object with a timestamp or specific fields

## Usage

``` r
impute_time(x, time, tz, ...)

impute_date(x, time, ..., res = "day")

impute_time_min(x, tz = "+1400", ...)

impute_date_min(x, ..., res = "day")

impute_time_max(x, tz = "-1200", ...)

impute_date_max(x, ..., res = "day")

impute_time_mid(x, tz = "GMT", ...)

impute_date_mid(x, ..., res = "day")

# Default S3 method
impute_time(x, time, tz = "GMT", ...)

# S3 method for class 'POSIXt'
impute_time(x, time, tz = "GMT", ...)

# S3 method for class 'partial_time'
impute_time(x, time, tz = "GMT", ..., res = NULL)
```

## Arguments

- x:

  a datetime-like object to impute

- time:

  the time to impute from: a `partial_time`, or a value that
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  converts to one, such as text, a `Date` or a `POSIXct`. A `POSIXct`
  gives its time of day and its own UTC offset, and a `Date` gives a
  date only. Text with no offset takes the assumed one, as any value
  read from text does (see
  [parttime_options](https://humanpred.github.io/parttime/reference/parttime_options.md)).

- tz:

  the UTC offset to impute where neither `x` nor `time` has one: a
  number of minutes, text among `"UTC"`, `"GMT"`, `"Z"`, `"+HHMM"`,
  `"+HH:MM"` and `"+HH"`, or `NA` to leave the offset unknown. It is
  read as the option `parttime.assume_tz_offset` is (see
  [parttime_options](https://humanpred.github.io/parttime/reference/parttime_options.md)),
  so a time zone name is an error. When `res` stops before the offset,
  the offset of `time` is set aside and `tz` is imputed in its place.

- ...:

  additional individual named fields to impute. Can be one of "year",
  "month", "day", "hour", "min", "sec", "tzhour"

- res:

  the last field to impute: one of `"year"`, `"month"`, `"day"`,
  `"hour"`, `"min"`, `"sec"` and `"tzhour"`, or `NULL` to impute every
  field, which `"tzhour"` does too. Anything else is an error. For the
  `impute_date` family of functions, defaults to `"day"`, or `NULL`
  otherwise.

## Value

a new `partial_time` with specified fields imputed by values provided by
the imputation `time`

## Details

`impute_time_min()` and `impute_time_max()` give the earliest and the
latest time a value can denote. Where the offset of a value is unknown
they impute the offset at which a clock time comes first, +14:00, and
last, -12:00. `impute_time_mid()` imputes UTC there.
