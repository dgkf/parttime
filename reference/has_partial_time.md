# Test whether a partial_time object's time components are incomplete

Test whether a partial_time object's time components are incomplete

## Usage

``` r
has_partial_time(x)
```

## Arguments

- x:

  a partial_time object to test for incompleteness

## Value

A logical vector indicating whether each element of a `partial_time` has
any missing time fields.

## Examples

``` r
has_partial_time(as.parttime(c("2015-04-13", "2015-04-13T10:30:15")))
#>          2015-04-13 2015-04-13T10:30:15 
#>                TRUE               FALSE 
```
