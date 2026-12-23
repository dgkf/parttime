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

`partial_time` objects only implement binary operators `==` and `!=`.
For other operators, `partial_time`s are first converted to
`partial_timespan`s for operator evaluation.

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
