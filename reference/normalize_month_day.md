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
x <- as.parttime(c("2019", "2019-02-31", "2019-01-05", "2016-02-31", "2016-01-05"))
#> Warning: Values could not be parsed (2 of 5 (40.0%)). Examples of unique failing
#> formats:
#> 
#>     '2019-02-31'  
parttime:::normalize_month_day(x)
#> <partial_time<YMDhms+tz>[5]> 
#> [1] "2019"       NA           "2019-01-05" NA           "2016-01-05" 
```
