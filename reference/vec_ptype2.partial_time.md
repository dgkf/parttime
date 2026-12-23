# Common type of a partial_time and a date or date-time

Combining a `partial_time` with a `Date` or a `POSIXct` gives a
`partial_time`, whichever comes first. That is what
[`vctrs::vec_c()`](https://vctrs.r-lib.org/reference/vec_c.html),
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html),
[`dplyr::if_else()`](https://dplyr.tidyverse.org/reference/if_else.html),
[`dplyr::coalesce()`](https://dplyr.tidyverse.org/reference/coalesce.html)
and joins use, and [`c()`](https://rdrr.io/r/base/c.html) when its first
argument is a `partial_time`.

## Usage

``` r
# S3 method for class 'partial_time.Date'
vec_ptype2(x, y, ...)

# S3 method for class 'Date.partial_time'
vec_ptype2(x, y, ...)

# S3 method for class 'partial_time.POSIXct'
vec_ptype2(x, y, ...)

# S3 method for class 'POSIXct.partial_time'
vec_ptype2(x, y, ...)
```

## Arguments

- x, y:

  vectors, one of them a `partial_time`

- ...:

  unused

## Value

An empty `partial_time`, the type of the combination.

## Details

The other values are converted as
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
converts them: a `Date` has no time of day, and a `POSIXct` keeps the
offset it has at that instant.

Text has no common type with a `partial_time`, so those functions refuse
the combination, as they refuse a `Date` with text. Text that does not
parse would otherwise become a missing value, and a join would match it
to a missing key. Convert text with
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
first. [`c()`](https://rdrr.io/r/base/c.html) with a `partial_time`
first does that itself; see
[`c.partial_time()`](https://humanpred.github.io/parttime/reference/c.partial_time.md).

## Examples

``` r
x <- as.parttime(c("2019", "2020-02"))
vctrs::vec_c(x, as.Date("2022-05-06"))
#> <partial_time<YMDhms+tz>[3]> 
#> [1] "2019"       "2020-02"    "2022-05-06" 
vctrs::vec_c(as.Date("2022-05-06"), x)
#> <partial_time<YMDhms+tz>[3]> 
#> [1] "2022-05-06" "2019"       "2020-02"    

# text is converted first
vctrs::vec_c(x, as.parttime("2021-03-04"))
#> <partial_time<YMDhms+tz>[3]> 
#> [1] "2019"       "2020-02"    "2021-03-04" 
```
