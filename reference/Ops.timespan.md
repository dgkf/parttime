# Handler for Ops generics for timespan objects

Handler for Ops generics for timespan objects

## Usage

``` r
# S3 method for class 'timespan'
Ops(e1, e2)
```

## Arguments

- e1:

  objects

- e2:

  objects

## Value

the binary operator result of `partial_timespan` `e1` with `e2`. See
Details for more information on operator behaviors.

## Details

Only `<`, `<=`, `>` and `>=` are defined, and only for two timespans,
which are recycled to a common length. Every other operator, `==` and
`!=` included, and every other type on the other side stops with an
error that names the operator and the classes of its operands.
