# Get the elementwise minimum of parttime vectors

Get the elementwise minimum of parttime vectors

## Usage

``` r
# S3 method for class 'partial_time'
pmin(..., na.rm = FALSE)
```

## Arguments

- ...:

  numeric or character arguments (see Note).

- na.rm:

  a logical (`TRUE` or `FALSE`) indicating whether missing values should
  be removed.

## Value

A `partial_time` vector with length equal to the maximum length of the
vectors provided where each value is the minimum of the recycled values
of each vector argument.
