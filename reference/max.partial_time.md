# Get the maximum of a parttime vector

Get the maximum of a parttime vector

## Usage

``` r
# S3 method for class 'partial_time'
max(..., na.rm = FALSE, na.warn = TRUE)

# S3 method for class 'partial_time'
range(..., na.rm = FALSE, na.warn = TRUE)
```

## Arguments

- ...:

  `partial_time` vectors, or values
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  converts. They are combined into one vector.

- na.rm:

  whether missing values and unknown fields are set aside. See "Partial
  values".

- na.warn:

  whether to warn, when `na.rm` is `TRUE`, of the fields that are
  unknown in every value.

## Value

For [`max()`](https://rdrr.io/r/base/Extremes.html), a `partial_time` of
length one. For [`range()`](https://rdrr.io/r/base/range.html), a
`partial_time` of length two: the minimum, then the maximum.

## Details

Values are compared as they read in UTC, so a value recorded with a UTC
offset is placed by the time it denotes and not by the time as written:
`23:00-05:00` is later than `03:00Z` on the next day. The value returned
keeps the offset it was written with. A value whose offset is unknown is
compared as written.
[`xtfrm.partial_time()`](https://humanpred.github.io/parttime/reference/xtfrm.partial_time.md)
describes the key, which [`sort()`](https://rdrr.io/r/base/sort.html)
and [`order()`](https://rdrr.io/r/base/order.html) use too, and the two
cases in which a partial value with an offset is placed otherwise than
`<` finds.

The result is always one of the values given, never a mixture of fields
from several. Of no values, or of only missing values with
`na.rm = TRUE`, it is a missing value, with a warning.

## Partial values

An unknown field is treated as `NA` is in `max(c(1, NA))`. The fields
are compared in turn from the year down, each among the values that are
still level on the fields before it.

- With `na.rm = FALSE`, when any of the values still level has the field
  unknown, those values stay and the others are set aside: what is
  unknown could be anything, so a value that says more cannot be
  preferred to it. Both [`max()`](https://rdrr.io/r/base/Extremes.html)
  and [`min()`](https://rdrr.io/r/base/Extremes.html) of `"2019"` and
  `"2019-02"` are therefore `"2019"`. The result is the value that says
  least among those that share the greatest (for
  [`min()`](https://rdrr.io/r/base/Extremes.html), the least) leading
  fields. A wholly missing value has every field unknown, so the result
  is missing when there is one.

- With `na.rm = TRUE`, an unknown field is set aside instead: the values
  that have the field are compared and the others are dropped, so
  [`max()`](https://rdrr.io/r/base/Extremes.html) of `"2019"` and
  `"2019-02"` is `"2019-02"`. Wholly missing values are dropped first.
  Unless `na.warn = FALSE`, a warning names the fields that are unknown
  in every value, which stay unknown in the result.

A field unknown in every value still level decides nothing, and the next
field is compared.

## Elementwise extremes

parttime has no [`pmax()`](https://rdrr.io/r/base/Extremes.html) or
[`pmin()`](https://rdrr.io/r/base/Extremes.html) of its own.
[`base::pmax()`](https://rdrr.io/r/base/Extremes.html) and
[`base::pmin()`](https://rdrr.io/r/base/Extremes.html) work on a
`partial_time` through `<`, [`is.na()`](https://rdrr.io/r/base/NA.html)
and assignment: they recycle and treat a missing value as they do for
any vector, and they follow the UTC offset as `<` does.

Give them `partial_time` arguments: convert anything else with
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
first.

- The first argument must be a `partial_time`. With text first, as in
  `pmax("2020", x)`, base R returns a list and gives no warning.

Where `<` cannot say which of two values is the earlier, the value of
the argument that comes first is kept, so the result can depend on the
order of the arguments. That is so for `"2017"` and `"2017-01"`, and for
two values with unknown offsets that are about a day apart or less.
Their `na.rm` concerns wholly missing values only, not unknown fields.

## Examples

``` r
x <- as.parttime(c("2019", "2018", "2019-02", "2018-03"))

# the month of "2019" is unknown, so it may be later than February 2019
max(x)
#> <partial_time<YMDhms+tz>[1]> 
#> [1] "2019" 
# and that of "2018" may be earlier than March 2018
min(x)
#> <partial_time<YMDhms+tz>[1]> 
#> [1] "2018" 
range(x)
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2018" "2019" 

# setting unknown fields aside
max(x, na.rm = TRUE, na.warn = FALSE)
#> <partial_time<YMDhms+tz>[1]> 
#> [1] "2019-02" 
min(x, na.rm = TRUE, na.warn = FALSE)
#> <partial_time<YMDhms+tz>[1]> 
#> [1] "2018-03" 

# 23:00-05:00 is 04:00 in UTC on the next day
max(as.parttime(c("2020-01-01T03:00Z", "2019-12-31T23:00-05:00")))
#> <partial_time<YMDhms+tz>[1]> 
#> [1] "2019-12-31 23:00-05:00" 
```
