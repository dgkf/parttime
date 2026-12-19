# Equal comparison handler for partial_time objects

Equal comparison handler for partial_time objects

## Usage

``` r
eq_parttimes(generic, e1, e2)
```

## Arguments

- generic:

  the generic operator selected

- e1:

  objects

- e2:

  objects

## Examples

``` r
x <- as.parttime(c("2019", "2018-01-04", NA, "2011"))
y <- as.parttime(c("2019", "2018-01-03", NA, "2010-01"))

x == y
#> [1]    NA FALSE    NA FALSE
```
