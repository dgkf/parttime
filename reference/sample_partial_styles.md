# Find unique forms of missingness

Find unique forms of missingness

## Usage

``` r
sample_partial_styles(x)
```

## Arguments

- x:

  A `partial_time` vector

## Value

The indices of the first instance of unique forms of missingness

## Examples

``` r
x <- as.parttime(c("2022", "2023", "2021-01", "2024-12"))
x[parttime:::sample_partial_styles(x)]
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2022"    "2021-01" 
```
