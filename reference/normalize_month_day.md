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
x <- as.parttime(c("2019", "2019-02", "2019-01-05", "2016-02", "2016-01-05"))
# a day written into the field matrix is not checked, which is how
# imputation leaves a day its month does not have
vctrs::field(x, "pttm_mat")[c(2, 4), "day"] <- 31
parttime:::normalize_month_day(x)
#> <partial_time<YMDhms+tz>[5]> 
#> [1] "2019"       "2019-02-28" "2019-01-05" "2016-02-29" "2016-01-05" 
```
