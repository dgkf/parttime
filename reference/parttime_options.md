# Options that parttime reads

parttime reads two options. Neither is set when the package loads: an
option that is unset takes the default given here.

## `parttime.assume_tz_offset`

The UTC offset given to a value that was recorded without one, such as
`"2019-07-01T10:00"`. The default is UTC, so that a script gives the
same result on every computer, whatever time zone it is run in.

The offset is assumed when a value is made (by
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
or
[`parttime()`](https://humanpred.github.io/parttime/reference/parttime.md)),
so changing the option does not change values that already exist. A
value that was recorded with an offset keeps it.

The option takes one of:

- unset (`NULL`), `0`, `"UTC"` or `"GMT"`: assume UTC.

- a number: a fixed offset in minutes, such as `-240` for four hours
  behind UTC.

- text of the form `"+HHMM"` or `"-HHMM"`: a fixed offset, such as
  `"+0530"`. The sign and a leading zero may be left out.

- `NA`: assume nothing. The offset stays unknown, so two such values a
  few hours apart cannot be put in order, and the value does not convert
  to a `POSIXct`.

The size of the offset is not checked, only that the minutes of the text
form are below 60.

A time zone name such as `"America/New_York"` is an error. One offset
per value cannot follow a zone through its clock changes, and a partial
value may span one. Handling of time zones, including local time and the
uncertainty of an offset that was not recorded, is planned for a later
version.

## `parttime.print_verbose`

`TRUE` or `FALSE` (the default): whether a value is printed with the
fields that are unknown, shown as `?`, where they are otherwise left
out.

## Examples

``` r
as.parttime("2019-07-01T10:00") < as.parttime("2019-07-01T11:00+02:00")
#> [1] FALSE

# a fixed offset, with the option restored afterwards
old <- options(parttime.assume_tz_offset = "+0200")
as.parttime("2019-07-01T10:00") < as.parttime("2019-07-01T11:00+02:00")
#> [1] TRUE
options(old)
```
