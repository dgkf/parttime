# Test whether a timespan includes a value that reads as a partial time

The value is included when every time it can denote lies within the
timespan.

## Usage

``` r
# Default S3 method
includes.timespan(e1, e2)
```

## Arguments

- e1:

  object to test whether includes `e2`, a `partial_time` or a `timespan`

- e2:

  object to test whether included in `e1`. A `Date`, a `POSIXct` or
  `POSIXlt` and a character vector are read with
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  first.

## Value

A logical vector indicating whether `e1` includes `e2`
