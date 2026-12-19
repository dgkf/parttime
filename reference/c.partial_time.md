# Concatenate partial_time objects

Concatenate partial_time objects

## Usage

``` r
# S3 method for class 'partial_time'
c(...)
```

## Arguments

- ...:

  `partial_time` objects to concatenate

## Value

A `partial_time` object.

## Examples

``` r
c(as.parttime("2015-04"), as.parttime("2016-08-01"))
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2015-04"    "2016-08-01" 
```
