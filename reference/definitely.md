# "Definitely" generic for resolving uncertainty

"Definitely" generic for resolving uncertainty

## Usage

``` r
definitely(x, ...)
```

## Arguments

- x:

  an uncertain object to resolve

- ...:

  additional paramters used by class-specific functions

## Value

A logical vector indicating whether the partial time comparison is
possibly or definitely true provided any uncertainty represented in the
`partial_time` inputs. A comparison with a missing value is not
uncertain but missing, and is `NA` from both
[`possibly()`](https://humanpred.github.io/parttime/reference/possibly.md)
and `definitely()`.

## See also

Other uncert-resolvers:
[`possibly()`](https://humanpred.github.io/parttime/reference/possibly.md)
