# Test whether a partial_time object is incomplete

Test whether a partial_time object is incomplete

## Usage

``` r
has_partial(x, ..., components = NULL)
```

## Arguments

- x:

  a partial_time object to test for incompleteness

- ...:

  additional arguments unused

- components:

  components to include in testing. Defaults to every component the
  object carries.

## Value

A logical vector indicating whether each element of a `partial_time` has
any missing datetime fields.

## Examples

``` r
has_partial(as.parttime(c("2015", "2015-04-13T10:30:15")))
#>                2015 2015-04-13T10:30:15 
#>                TRUE               FALSE 
has_partial(as.parttime("2015-04"), "year", "month")
#> 2015-04 
#>   FALSE 
```
