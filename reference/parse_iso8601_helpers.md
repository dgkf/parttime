# Inspecting and manipulating intermediate iso8601 matrices

An "iso8601 matrix" is a matrix of the various capture groups extraced
from a an iso8601 datetime string. These groups represent a superset of
the fields used by partial time objects, including representation for
less common datetime formats like yeardays, yearweeks or weekdays.
Because the standard provides a number of different combinations of
fields that represent valid strings, these functions serves to provide
convenience functions for testing or manipulating these less canonical
representations.

## Usage

``` r
is_iso8601_form(x, fields)

is_iso8601_weekday(x)

is_iso8601_yearday(x)

is_iso8601_frac(x)

is_missing_iso8601_week(x)

recalc_ymd_from_weekday(x)

recalc_md_from_yearday(x)

recalc_ms_from_frac(x)
```

## Arguments

- x:

  A `numeric` matrix of possible iso8601 fields

- fields:

  A `character` vector of fields

## is_iso8601\_\* functions

Test whether rows of the matrix represent a specific form, as evident by
non-missing values in specific fields.

## is_missing_iso8601_week

Test whether rows of the matrix give a week that their year does not
have. A year has 52 or 53 ISO 8601 weeks, numbered from 1.

## recalc\_\* functions

Calculate canonical datetime fields from alternative representations

`recalc_ymd_from_weekday()` follows ISO 8601: week 1 is the week that
holds 4 January, and a week runs from Monday (weekday 1) to Sunday
(weekday 7). The first days of week 1 can therefore be in the calendar
year before, and the last days of the last week in the calendar year
after, so the year is recalculated with the month and day.

`recalc_ms_from_frac()` reads `frac` as a fraction of the last time
field written: of the hour when there is no minute, and of the minute
otherwise.
