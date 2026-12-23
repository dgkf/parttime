# Test whether one timespan lies within another

`e1` includes `e2` when `e2` starts no earlier and ends no later than
`e1`, with every unknown field and unknown UTC offset of a bound taken
at the value that makes its timespan widest. A bound that `e1` excludes
and `e2` includes must lie strictly inside `e1`. A bound with no known
field is open-ended: it includes any bound, and is included only by
another such bound.

## Usage

``` r
# S3 method for class 'timespan'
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
