# Test whether a partial_time object's date components are incomplete

Test whether a partial_time object's date components are incomplete

## Usage

``` r
has_partial_date(x)
```

## Arguments

- x:

  a partial_time object to test for incompleteness

## Value

A logical vector indicating whether each element of a `partial_time` has
any missing date fields.

## Examples

``` r
has_partial_date(as.parttime(c("2015-04", "2015-04-13")))
#>    2015-04 2015-04-13 
#>       TRUE      FALSE 
```
