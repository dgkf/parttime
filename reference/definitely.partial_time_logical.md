# Determine whether a partial_time logical matrix is definitely TRUE

Determine whether a partial_time logical matrix is definitely TRUE

## Usage

``` r
# S3 method for class 'partial_time_logical'
definitely(x, by = ncol(attr(x, "pttm_lgl")), ...)
```

## Arguments

- x:

  a partial_time_logical matrix for coersion

- by:

  the resolution of assessment, a column or index

- ...:

  additional arguments unused

## Value

A logical vector indicating whether the partial time comparison is
possibly or definitely true provided any uncertainty represented in the
`partial_time` inputs. A comparison with a missing value is not
uncertain but missing, and is `NA` from both
[`possibly()`](https://humanpred.github.io/parttime/reference/possibly.md)
and
[`definitely()`](https://humanpred.github.io/parttime/reference/definitely.md).

## Examples

``` r

x <- as.parttime(c("", "2019", "2018-01-02"))
#> Warning: Values could not be parsed (1 of 3 (33.3%)). Examples of unique failing
#> formats:
#> 
#>     ''  
y <- as.parttime(c("2018", "2019-02", "2018-02"))

definitely(x != y)
#> [1]    NA FALSE  TRUE
definitely(x != y, by = "year")
#> [1]    NA FALSE FALSE
```
