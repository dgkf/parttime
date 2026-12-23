# Handler for Ops generics for partial_time objects

Handler for Ops generics for partial_time objects

## Usage

``` r
# S3 method for class 'partial_time'
Ops(e1, e2)
```

## Arguments

- e1:

  objects

- e2:

  objects

## Value

the binary operator result of `partial_time` `e1` with `e2`. See Details
for more information on operator behaviors.

## Details

Only the six comparison operators are defined. `==` and `!=` compare the
fields of the two values; for `<`, `<=`, `>` and `>=` the values are
first converted to timespans. Every other operator, such as `-`, `+`
with a number or a unary `-`, stops with an error that names the
operator and the classes of its operands, and so does
[`diff()`](https://rdrr.io/r/base/diff.html), which subtracts. Adding a
lubridate `Period` has a method of its own.

`<`, `<=`, `>` and `>=` answer for every time the two values can denote:
an unknown field can be anything in its range, and an unknown offset
anything from -12:00 to +14:00. The answer is `TRUE` when the relation
holds for every such pair of times, `FALSE` when it holds for none, and
`NA` otherwise.

`==` is `TRUE` only for two values that each denote one time, and the
same one. It is `FALSE` when one value ends before the other begins, or
when both are recorded at the same offset and a field known to both
differs. In every other case it is `NA`; that includes two values at
different or unknown offsets whose times interleave without ever
coinciding. `!=` is the negation of `==`.

A `Date`, a `POSIXct` or `POSIXlt`, or a character vector on either side
of a comparison is read with
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
first. A `Date` therefore compares as a day whose time of day is
unknown, at the assumed UTC offset, and a date-time as the one time it
is, at its own UTC offset. A value of any other type is an error.

A bare `NA`, which is logical, compares as a missing value, so `x == NA`
is `NA` for every element. A missing number is still a number:
`x == NA_real_` and `x == NA_integer_` stop with the error that the
operator is not defined for a `partial_time` and a number, as `x == 1`
does.

The two sides are recycled to a common length by the rules of
[`vctrs::vec_recycle_common()`](https://vctrs.r-lib.org/reference/vec_recycle.html):
a side of length one is repeated, and any other pair of unequal lengths
is an error.

## See also

possibly definitely

## Examples

``` r
#                 when assume_tz "GMT"         when assume_tz NA
#                 ---------------------------  ---------------------------
#                 raw    possibly  definitely  raw   possibly  definitely
#                 -----  --------- ----------  ----- --------- -----------
#     1998 < 1999 TRUE   TRUE      TRUE        NA    TRUE      FALSE
#     1998 < 1997 FALSE  FALSE     FALSE       NA    TRUE      FALSE
#     1999 < 1999 NA     TRUE      FALSE       NA    TRUE      FALSE
# 1998 < 1999/1/3 TRUE   TRUE      TRUE        TRUE  TRUE      TRUE

parttime(1998) < parttime(1999)
#> [1] TRUE
parttime(1998) < parttime(1997)
#> [1] FALSE
parttime(1999) < parttime(1999)
#> [1] NA
parttime(1998) < parttime(1999, 1, 3)
#> [1] TRUE
```
