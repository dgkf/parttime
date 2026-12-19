# Rank a partial_time for base sorting and ordering

[`base::sort()`](https://rdrr.io/r/base/sort.html) and
[`base::order()`](https://rdrr.io/r/base/order.html) reach a classed
vector through [`base::xtfrm()`](https://rdrr.io/r/base/xtfrm.html).
Without a method they do not fall back to anything meaningful for a
record type: [`order()`](https://rdrr.io/r/base/order.html) returns the
identity permutation and [`sort()`](https://rdrr.io/r/base/sort.html)
returns an empty vector, both without a warning. This makes them agree
with
[`vctrs::vec_order()`](https://vctrs.r-lib.org/reference/vec_order.html),
which ranks by component from the year down.

## Usage

``` r
# S3 method for class 'partial_time'
xtfrm(x)
```

## Arguments

- x:

  a partial_time object

## Value

An integer vector of ranks.

## Details

A wholly missing value ranks `NA`, so
[`sort()`](https://rdrr.io/r/base/sort.html) drops it as it does for any
other vector.

## Examples

``` r
x <- as.parttime(c("2015-04-13", "2015", "2015-04", "2014-12-31"))
order(x)
#> [1] 4 1 3 2
format(sort(x))
#> [1] "\"2014\033[38;5;246m-\033[39m12\033[38;5;246m-\033[39m31\""                      
#> [2] "\"2015\033[38;5;246m-\033[39m\033[38;5;246m0\033[39m4\033[38;5;246m-\033[39m13\""
#> [3] "\"2015\033[38;5;246m-\033[39m\033[38;5;246m0\033[39m4\""                         
#> [4] "\"2015\""                                                                        
```
