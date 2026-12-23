# Subset a partial time comparison

Keeps the class and the answers at every resolution of the elements
selected, so that
[`possibly()`](https://humanpred.github.io/parttime/reference/possibly.md)
and
[`definitely()`](https://humanpred.github.io/parttime/reference/definitely.md)
still apply to the result. An index beyond the end selects a comparison
that is `NA` throughout, as it selects `NA` from a logical vector.

## Usage

``` r
# S3 method for class 'partial_time_logical'
x[i]

# S3 method for class 'partial_time_logical'
x[...] <- value

# S3 method for class 'partial_time_logical'
x[[...]] <- value
```

## Arguments

- x:

  a `partial_time_logical`, the result of comparing partial times

- i:

  the elements to select: positive or negative positions, or a logical
  vector. All elements when missing.

- ...:

  the elements an assignment names

- value:

  the value an assignment gives

## Value

A `partial_time_logical` of the selected comparisons. The assignment
forms do not return.

## Details

A comparison cannot be assigned into: `cmp[i] <- value` and
`cmp[[i]] <- value` stop with an error, because one logical value does
not say what the answer is at every resolution. Convert the comparison
with
[`possibly()`](https://humanpred.github.io/parttime/reference/possibly.md),
[`definitely()`](https://humanpred.github.io/parttime/reference/definitely.md)
or [`as.logical()`](https://rdrr.io/r/base/logical.html) first and
assign into that. [`ifelse()`](https://rdrr.io/r/base/ifelse.html)
assigns into its test, so it needs the converted comparison too.

## Examples

``` r
cmp <- as.parttime(c("2019", "2020", "2021")) < as.parttime("2020-06")
cmp[2:3]
#> [1]    NA FALSE
possibly(cmp[2:3])
#> [1]  TRUE FALSE
definitely(cmp[-1])
#> [1] FALSE FALSE

# settle the comparison, then assign
settled <- possibly(cmp)
settled[2] <- FALSE
settled
#> [1]  TRUE FALSE FALSE
```
