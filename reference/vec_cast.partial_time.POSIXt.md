# Cast a date-time to a partial time

A `POSIXct` carries every component, including the UTC offset, which is
read from the value rather than assumed. The offset is the one in force
at that instant, so a zone observing daylight saving gives different
offsets either side of the change.

## Usage

``` r
# S3 method for class 'partial_time.POSIXt'
vec_cast(
  x,
  to,
  ...,
  missing_year = FALSE,
  missing_month = FALSE,
  missing_day = FALSE,
  missing_hour = FALSE,
  missing_minute = FALSE,
  missing_second = FALSE,
  missing_tz = FALSE
)
```

## Arguments

- x:

  Vectors to cast.

- to:

  Type to cast to. If `NULL`, `x` will be returned as is.

- ...:

  For `vec_cast_common()`, vectors to cast. For `vec_cast()`,
  `vec_cast_default()`, and `vec_restore()`, these dots are only for
  future extensions and should be empty.

- missing_year, missing_month, missing_day, missing_hour,
  missing_minute, missing_second, missing_tz:

  a logical vector, recycled to the length of `x`, marking the elements
  whose component was never collected.

## Value

A `partial_time` vector

## Details

That offset is kept whatever it is. The range of -12:00 to +14:00 that
[`parttime()`](https://humanpred.github.io/parttime/reference/parttime.md)
holds a written offset to is not applied, because the time zone database
gives offsets outside it for some real date-times: the local mean time
of `Asia/Manila` in 1800 is 15:56 behind UTC, and that of
`America/Juneau` in 1850 is 15:02 ahead.

Reading a value collected to a coarser precision fills the components
below it, so a day-precision observation arrives at midnight in some
zone. Every component, the offset included, can be marked per element,
so a column holding a mixture of precisions can be restored to the
partial values it came from.

## Examples

``` r
as.parttime(as.POSIXct("2001-06-15 10:30:15", tz = "UTC"))
#> <partial_time<YMDhms+tz>[1]> 
#> [1] "2001-06-15 10:30:15" 

# a value collected only to the day, whose time of day is an artefact
as.parttime(
  as.POSIXct("2001-06-15 00:00:00", tz = "UTC"),
  missing_hour = TRUE, missing_minute = TRUE, missing_second = TRUE,
  missing_tz = TRUE
)
#> <partial_time<YMDhms+tz>[1]> 
#> [1] "2001-06-15" 
```
