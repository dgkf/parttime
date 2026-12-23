# Normalize days in month back to day limit for a given month

Normalize days in month back to day limit for a given month

## Usage

``` r
normalize_month_day(x)
```

## Arguments

- x:

  a vector of parttime objects with days which may exceed viable days of
  month

## Value

a vector of `partial_time` objects with normalized days of the month

## Examples

``` r
x <- parttime(
  year = c(2019, 2019, 2019, 2016, 2016),
  month = c(NA, 2, 1, 2, 1),
  day = c(NA, 31, 5, 31, 5)
)
parttime:::normalize_month_day(x)
#> <partial_time<YMDhms+tz>[5]> 
#> [1] "2019"       "2019-02-28" "2019-01-05" "2016-02-29" "2016-01-05" 
```
