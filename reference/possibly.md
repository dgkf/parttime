# "Possibly" generic for resolving uncertainty

"Possibly" generic for resolving uncertainty

## Usage

``` r
possibly(x, ...)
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
uncertain but missing, and is `NA` from both `possibly()` and
[`definitely()`](https://humanpred.github.io/parttime/reference/definitely.md).

## See also

Other uncert-resolvers:
[`definitely()`](https://humanpred.github.io/parttime/reference/definitely.md)
