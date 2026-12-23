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

  the components to test: bare component names, or expressions that give
  a character vector of component names. See Details. When any are given
  they are used in place of `components`.

- components:

  a character vector of the components to test. Defaults to every
  component the object carries.

## Value

A logical vector indicating whether each element of a `partial_time` has
any missing datetime fields.

## Details

A component given in `...` is read in one of two ways. A bare name that
is the name of a component, such as `month`, is that component. Anything
else is evaluated and must give a character vector of component names,
so a literal `"month"`, a variable holding it and a call such as
`c("year", "month")` all work.

A bare component name is ambiguous, and an error, when a variable of
that name holds a character value that names another component: with
`month <- "day"`, `has_partial(x, month)` could mean either. Write
`"month"` in quotes for the component, or pass the variable through
`components`, which is always evaluated. A name that is unbound, bound
to something that is not character (such as the lubridate function
[`month()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md))
or bound to its own name is the component.

## Examples

``` r
has_partial(as.parttime(c("2015", "2015-04-13T10:30:15")))
#>                2015 2015-04-13T10:30:15 
#>                TRUE               FALSE 
has_partial(as.parttime("2015-04"), "year", "month")
#> 2015-04 
#>   FALSE 
has_partial(as.parttime("2015-04"), day)
#> 2015-04 
#>    TRUE 

comp <- c("year", "day")
has_partial(as.parttime("2015-04"), comp)
#> 2015-04 
#>    TRUE 
```
