# Add a lubridate Period to a partial_time, or subtract one

`x + period`, `period + x` and `x - period` add each field of the period
to the same field of the value, or take it away: the years to the year,
the months to the month, and so on down to the seconds. The UTC offset
is kept.

## Usage

``` r
# S4 method for class 'partial_time,Period'
e1 + e2

# S4 method for class 'Period,partial_time'
e1 + e2

# S4 method for class 'partial_time,Period'
e1 - e2
```

## Arguments

- e1, e2:

  A `partial_time` and a lubridate `Period`. For `+` they may be in
  either order; for `-` the `partial_time` comes first.

## Value

A `partial_time` of the common length of `e1` and `e2`.

## Details

A field of the value that is unknown stays unknown, and nothing is
carried out of it: what the period holds for that field is dropped.
Adding a day to `"2019-06"` gives `"2019-06"`, and so does adding forty
days.

A sum outside the range of its field carries over into the fields above,
as it does for the replacement accessors (see
[parttime_access_and_assign](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)):
the 31st of December plus one day is the 1st of January, and a carry of
any length is exact. A day past the end of its month counts on into the
next, so the 31st of January plus one month is the 3rd of March (the 2nd
in a leap year); lubridate gives `NA` for that sum. An unknown field
absorbs what is carried into it, as described there: 30 hours added to
10:00 of an unknown day give 16:00 of an unknown day.

The value and the period are recycled to a common length: either may
have length one, and otherwise the lengths must be the same. A missing
period gives a missing value. `period - x` is not defined and is an
error.

## Examples

``` r
x <- as.parttime(c("2019-12-31T23:30", "2019-06", NA))

x + lubridate::days(1)
#> <partial_time<YMDhms+tz>[3]> 
#> [1] "2020-01-01 23:30" "2019-06"          NA                 
lubridate::minutes(45) + x
#> <partial_time<YMDhms+tz>[3]> 
#> [1] "2020-01-01 00:15" "2019-06"          NA                 
x - lubridate::period(month = 1:3)
#> <partial_time<YMDhms+tz>[3]> 
#> [1] "2019-12-01 23:30" "2019-04"          NA                 
```
