# Reflow potentially invalid time components to adjacent fields

A field outside its range is carried into the fields above it: 90
seconds become one minute and 30 seconds, hour -1 is 23:00 of the day
before, and day 70 of January is the 11th of March. A fraction of a day,
of an hour or of a minute is passed down to the field below.

## Usage

``` r
reflow_fields(fmat, days)
```

## Arguments

- fmat:

  a fields matrix as part of a partial_time or partial_difftime

- days:

  a logical indicating whether year and month should be consolidated
  into total days. If an integer is provided, days should represent the
  "leap-time" to add on top of non-leap conversion.

## Value

a fields matrix with appropriately ranged time components

## Details

A day is carried by counting days, so a carry of any length is exact, in
either direction, across leap years and across the year 0. Months are
brought into range first, and the day is counted from the first of that
month: month 2 with day 31 is the 3rd of March (the 2nd in a leap year).

An unknown field takes what is carried into it and stays unknown.
Nothing is carried on from it, and every known field keeps its own
remainder: 30 hours past 10:00 of an unknown day is 16:00 of an unknown
day.

A day can only be carried into a month that is known:

- With the month unknown, a day from 1 to 31 is left as it is, and any
  other day becomes unknown.

- With the month known and the year unknown, a day that the month holds
  in some year is left as it is, such as the 29th of February. Any other
  day is carried, and the month and the day are kept where they come out
  the same in every year: the 32nd of December is the 1st of January,
  while the 30th of February is the 1st or the 2nd of March, so its day
  becomes unknown.

No field, and no count of days from 1970-01-01, may be larger than
`2^52` (about 4.5e15) in size: R's `%/%` and `%%` are exact up to there.
A larger or an infinite value is an error, as is a year or a month with
a fraction. With `days` given, the fields are held to that size, and the
count of days and a fraction in the year or the month are not checked.

## Examples

``` r

# example with difftimes (when you only care about days of change)

x <- as.parttime("2019-06-23 04:33:21.123")
y <- as.parttime("2018-02-08 12:59:28.987")

diff_fields <- vctrs::field(x, "pttm_mat") - vctrs::field(y, "pttm_mat")

parttime:::reflow_fields(diff_fields)
#>                         year month day hour min    sec tzhour
#> 2019-06-23 04:33:21.123    1     4  14   15  33 52.136      0

# if we want to assume 0.25 leap days per year
parttime:::reflow_fields(diff_fields, days = TRUE)
#>                         year month day hour min    sec tzhour
#> 2019-06-23 04:33:21.123   NA    NA 469   21  33 52.136      0

# if we want to assert that there were no leap days
parttime:::reflow_fields(diff_fields, days = 0)
#>                         year month day hour min    sec tzhour
#> 2019-06-23 04:33:21.123   NA    NA 469   15  33 52.136      0
```
