# Not-equal comparison handler for partial_time objects

Not-equal comparison handler for partial_time objects

## Usage

``` r
neq_parttimes(generic, e1, e2)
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
x <- as.parttime(c("2019", "2018-01",    NA, "2011"))
y <- as.parttime(c("2019", "2018-01-03", NA, "2010-01"))

x != y
#> [1]   NA   NA   NA TRUE
```
