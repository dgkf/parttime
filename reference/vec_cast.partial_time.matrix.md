# Cast a matrix to a partial time

The matrix has one row for each value and one column for each field:
`year`, `month`, `day`, `hour`, `min`, `sec` and `tzhour` (the UTC
offset in hours). The columns are found by name, so they may be in any
order. A matrix that is not numeric, that lacks a field, names one twice
or has any other column is an error. A logical matrix that holds only
`NA`, which is what `matrix(NA, ...)` makes, is taken as missing
numbers.

## Usage

``` r
# S3 method for class 'partial_time.matrix'
vec_cast(x, to, ..., on.na = "warning")
```

## Arguments

- x:

  Vectors to cast.

- to:

  Type to cast to. If `NULL`, `x` will be returned as is.

- ...:

  For `vec_cast_common()`, vectors to cast. For `vec_cast()`,
  `vec_cast_default()`, and `vec_restore()`, these dots are only for
  future extensions and should be empty.

- on.na:

  a `function` used to signal a condition for new `NA` values introduced
  by coercion, a `character` value among `"error"`, `"warning"` or
  `"suppress"` (for silencing messages) or `NULL` equivalent to
  `"suppress"`.

## Value

A `partial_time` vector

## Details

A row that names no real date-time is made `NA` throughout and reported
through `on.na`, as text that names none is; see the Details of
[`parttime()`](https://humanpred.github.io/parttime/reference/parttime.md)
for what is refused.

## Examples

``` r
fields <- cbind(
  year = c(2019, 2020), month = c(3, NA), day = c(4, NA),
  hour = NA, min = NA, sec = NA, tzhour = 0
)
as.parttime(fields)
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2019-03-04" "2020"       
```
