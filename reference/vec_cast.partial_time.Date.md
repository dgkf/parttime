# Cast a Date to a partial time

A `Date` carries a year, month and day and no time of day, so the time
components are missing rather than zero. It names a calendar date rather
than an instant, so it carries no UTC offset either and takes the
assumed one, which makes `as.parttime(as.Date("2001-01-01"))` and
`as.parttime("2001-01-01")` the same value.

## Usage

``` r
# S3 method for class 'partial_time.Date'
vec_cast(
  x,
  to,
  ...,
  missing_year = FALSE,
  missing_month = FALSE,
  missing_day = FALSE
)
```

## Arguments

- x:

  Vectors to cast.

- to:

  Type to cast to. If `NULL`, `x` will be returned as is.

- ...:

  For `vec_cast_common()`, vectors to cast. For `vec_cast()`,
  `vec_cast_default()`, and `vec_restore()`, these dots are only for
  future extensions and should be empty.

- missing_year, missing_month, missing_day:

  a logical vector, recycled to the length of `x`, marking the elements
  whose component was never collected. A `Date` carries no time of day
  and names no instant, so the time components and the UTC offset are
  missing already and take no argument.

## Value

A `partial_time` vector

## Details

A partial date does not survive a `Date`: `"2001-01"` names a month, but
reading it gives the first day of that month, a day nobody collected.
The `missing_*` arguments mark such components per element, so a vector
holding a mixture of precisions can be restored to the partial values it
came from.

## Examples

``` r
as.parttime(as.Date(c("2001-01-01", NA)))
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2001-01-01" NA           

# the second value was collected to the month, so its day was never observed
as.parttime(
  as.Date(c("2001-01-15", "2001-02-01")),
  missing_day = c(FALSE, TRUE)
)
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2001-01-15" "2001-02"    
```
