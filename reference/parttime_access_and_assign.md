# Datetime component access and assignment functions

Read or replace one field of every element of a `partial_time`: the
year, the month, the day of the month (`mday()` and `day()` are the
same), the hour, the minute, the second, or the UTC offset (`tz()`).

## Usage

``` r
year(x)

year(x) <- value

month(x)

month(x) <- value

mday(x)

mday(x) <- value

day(x)

day(x) <- value

hour(x)

hour(x) <- value

minute(x)

minute(x) <- value

second(x)

second(x) <- value

tz(x)

tz(x) <- value

# S3 method for class 'partial_time'
year(x)

# S3 method for class 'partial_time'
year(x) <- value

# S4 method for class 'partial_time'
year(x) <- value

# S3 method for class 'partial_time'
month(x)

# S3 method for class 'partial_time'
month(x) <- value

# S4 method for class 'partial_time'
month(x) <- value

# S3 method for class 'partial_time'
mday(x)

# S3 method for class 'partial_time'
mday(x) <- value

# S3 method for class 'partial_time'
day(x) <- value

# S4 method for class 'partial_time'
day(x) <- value

# S3 method for class 'partial_time'
hour(x)

# S3 method for class 'partial_time'
hour(x) <- value

# S4 method for class 'partial_time'
hour(x) <- value

# S3 method for class 'partial_time'
minute(x)

# S3 method for class 'partial_time'
minute(x) <- value

# S4 method for class 'partial_time'
minute(x) <- value

# S3 method for class 'partial_time'
second(x)

# S3 method for class 'partial_time'
second(x) <- value

# S4 method for class 'partial_time'
second(x) <- value

# S3 method for class 'partial_time'
tz(x)

# S3 method for class 'partial_time'
tz(x) <- value
```

## Arguments

- x:

  A time-like object to access or assign to

- value:

  For assignment, a value to assign

## Value

The numeric vector associated with the accessor field. A replacement
gives `x` with the field replaced.

## Details

A value assigned outside the range of its field carries over into the
fields above it, as it does in lubridate and in `x[, "month"] <- 13`:
month 13 is January of the next year, day 0 is the last day of the month
before, and hour -1 is 23:00 of the day before. A carry of any length is
exact, so day 70 of January is the 11th of March.

A value within the range of its field changes no other field, as long as
the result is a date that exists. Where it is not, the day counts on
into the next month: assigning month 2 to the 31st of January gives the
3rd of March (the 2nd in a leap year). Assigning `NA` makes the field
unknown and changes no other field.

An unknown field absorbs what is carried into it: it stays unknown,
nothing is carried on from it, and the known fields keep their own
remainder. Assigning hour 25 to a value with an unknown day gives hour 1
and leaves the day unknown. A day is carried only into a month that is
known: with the month unknown, a day outside 1 to 31 becomes unknown.
With the month known and the year unknown, the day is carried where the
result is the same in every year, and becomes unknown where it depends
on the length of February.

The value assigned must be numeric or `NA`, and of length one or the
length of `x`. For the year, month, day, hour and minute it must be a
whole number; the second may have a fraction. A value that cannot be
carried exactly is an error: one beyond `2^52` (about 4.5e15) in size,
or one that leads to a count of days from 1970-01-01 beyond `2^52`.

`tz()` gives the UTC offset in minutes, such as 330 for +05:30, and `NA`
where no offset is known. This differs from
[`lubridate::tz()`](https://lubridate.tidyverse.org/reference/tz.html),
which gives the name of a time zone; a `partial_time` records an offset
and no zone. `tz(x) <- value` likewise takes minutes, which may have a
fraction, and stops for a time zone name. The size of the offset is not
checked, as for the option `parttime.assume_tz_offset` (see
[parttime_options](https://humanpred.github.io/parttime/reference/parttime_options.md)).
The assignment replaces the offset and leaves the date and the time of
day as they are, so the value then denotes another instant.

## Note

Care is taken to make these functions as compatible as possible with
similar datetime packages. However, some functions may be masked and
cause errors using their masking functions.

## Examples

``` r
x <- as.parttime(c("2019-01-31T10:20:30", "2019-06"))
month(x)
#> 2019-01-31T10:20:30             2019-06 
#>                   1                   6 
tz(x)
#> 2019-01-31T10:20:30             2019-06 
#>                   0                   0 

month(x) <- 13
x
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2020-01-31 10:20:30" "2020-01"             

day(x) <- NA
x
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2020-01-?? 10:20:30" "2020-01"             
```
