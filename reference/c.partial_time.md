# Concatenate partial_time objects

A character vector among the arguments is converted with
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md),
which warns of text it cannot parse and gives a missing value for it. A
`Date` or a `POSIXct` is converted through the common type it has with a
`partial_time`; see
[vec_ptype2.partial_time](https://humanpred.github.io/parttime/reference/vec_ptype2.partial_time.md).
Any other class is an error.

## Usage

``` r
# S3 method for class 'partial_time'
c(...)
```

## Arguments

- ...:

  `partial_time` objects to concatenate, character vectors, or values of
  a class that has a common type with a `partial_time`. The first must
  be a `partial_time`.

## Value

A `partial_time` object.

## Details

[`c()`](https://rdrr.io/r/base/c.html) chooses its method by its first
argument alone, so this method is reached only when that is a
`partial_time`: `c("2020", x)` is base R's concatenation of text and
does not give a `partial_time`.

Text is converted here and nowhere else.
[`vctrs::vec_c()`](https://vctrs.r-lib.org/reference/vec_c.html),
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
and the other functions built on vctrs refuse to combine a
`partial_time` with text.

## Examples

``` r
c(as.parttime("2015-04"), as.parttime("2016-08-01"))
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2015-04"    "2016-08-01" 
c(as.parttime("2015-04"), "2016-08-01", as.Date("2017-01-01"))
#> <partial_time<YMDhms+tz>[3]> 
#> [1] "2015-04"    "2016-08-01" "2017-01-01" 
```
