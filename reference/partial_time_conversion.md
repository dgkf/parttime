# Convert a partial time to a date or a date-time

[`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html),
[`as.POSIXlt()`](https://rdrr.io/r/base/as.POSIXlt.html) and
[`as.double()`](https://rdrr.io/r/base/double.html) give the instant a
value names, and [`as.Date()`](https://rdrr.io/r/base/as.Date.html)
gives the date of that instant.
[`as.numeric()`](https://rdrr.io/r/base/numeric.html) calls
[`as.double()`](https://rdrr.io/r/base/double.html).

## Usage

``` r
# S3 method for class 'partial_time'
as.POSIXlt(x, ..., warn = TRUE)

# S3 method for class 'partial_time'
as.Date(x, tz = "GMT", ..., warn = TRUE)

# S3 method for class 'partial_time'
as.double(x, ..., warn = TRUE)

# S3 method for class 'partial_time'
as.POSIXct(x, ..., warn = TRUE)
```

## Arguments

- x:

  A `partial_time` vector.

- ...:

  Further arguments passed to
  [`strptime()`](https://rdrr.io/r/base/strptime.html).

- warn:

  `TRUE` (the default) to warn when a value is partial.

- tz:

  The time zone whose clock the result is shown on. It does not change
  the instant. [`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html),
  [`as.POSIXlt()`](https://rdrr.io/r/base/as.POSIXlt.html) and
  [`as.double()`](https://rdrr.io/r/base/double.html) take it through
  `...`.

## Value

[`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html) gives a
`POSIXct` vector,
[`as.POSIXlt()`](https://rdrr.io/r/base/as.POSIXlt.html) a `POSIXlt`
vector and [`as.Date()`](https://rdrr.io/r/base/as.Date.html) a `Date`
vector. [`as.double()`](https://rdrr.io/r/base/double.html) gives the
seconds since 1970-01-01 00:00 UTC.

## Details

These classes hold complete values, so a partial value does not convert
exactly:

- a missing hour, minute or second is read as zero, so `"2019-03-04"`
  converts to midnight;

- a value with no year, no month or no day converts to `NA`;

- a value with no UTC offset names no instant and converts to `NA`. A
  value has no offset only when it was made while the option
  `parttime.assume_tz_offset` was `NA`, or was given none; see
  [parttime_options](https://humanpred.github.io/parttime/reference/parttime_options.md).

A conversion that meets one of these gives one warning.
[`as.Date()`](https://rdrr.io/r/base/as.Date.html) reads the time of day
only to place the instant, so it warns for a missing year, month, day or
offset and not for a missing time. To choose the missing values, fill
them in with
[`impute_time()`](https://humanpred.github.io/parttime/reference/impute_time.md)
before converting. A value that is wholly missing converts to `NA`
without a warning.

The UTC offset is taken out, so two values that name the same instant
with different offsets convert to the same result.
[`as.Date()`](https://rdrr.io/r/base/as.Date.html) gives the date of the
instant on the clock of `tz`, which is not always the date that was
written: `"2019-03-04T23:30-05:00"` is 04:30 UTC on 5 March, and
converts to `2019-03-05`.

## Examples

``` r
x <- as.parttime(c("2019-03-04T10:30:00", "2019-03-04T10:30:00+05:30"))
as.POSIXct(x)
#> [1] "2019-03-04 10:30:00 GMT" "2019-03-04 05:00:00 GMT"
as.Date(x)
#> [1] "2019-03-04" "2019-03-04"

# a date alone is partial: choose its time of day before converting
as.POSIXct(impute_time_min(as.parttime("2019-03-04")))
#> [1] "2019-03-04 GMT"
```
