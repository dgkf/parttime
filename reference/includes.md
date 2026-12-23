# Determine whether one object includes another

`e1` includes `e2` when every time that `e2` can denote is a time that
`e1` can denote. A missing value can denote any time, so it includes
everything and is included only in another missing value.

## Usage

``` r
includes(e1, e2)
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

## Details

The two arguments are recycled to a common length by the rules of
[`vctrs::vec_recycle_common()`](https://vctrs.r-lib.org/reference/vec_recycle.html).

## Examples

``` r
x <- as.parttime(c("2019", "2019-03-01"))

includes(x, as.parttime("2019-03"))
#> [1]  TRUE FALSE
includes(x, "2019-03")
#> [1]  TRUE FALSE
includes(x, as.Date("2019-03-01"))
#> [1] TRUE TRUE

includes(timespan("2019-03", "2019-06"), c("2019-04-15", "2019-06-01"))
#> [1]  TRUE FALSE
```
