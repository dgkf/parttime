# Parse cdisc datetime strings as parttime matrix

Parse cdisc datetime strings as parttime matrix

Parse iso8601 datetime strings as parttime matrix

Parse iso8601 datetime strings as timespan array

Parse a character vector to create a matrix of datetime fields

## Usage

``` r
parse_cdisc_datetime(x, warn = TRUE, ...)

parse_iso8601_datetime(x, warn = TRUE, ...)

parse_iso8601_datetime_as_timespan(x, ...)

parse_to_parttime_matrix(dates, regex = re_iso8601)
```

## Arguments

- x:

  A `character` vector of iso8601 datetime strings

- warn:

  A `logical`: whether to warn of a value that is parsed but that a
  partial time holds only in part, or handles only experimentally.
  `parse_iso8601_datetime()` warns of a week with no weekday, of which
  only the year is kept, and `parse_cdisc_datetime()` of an unknown
  component before a known one. A value that cannot be parsed is
  reported by
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  through `on.na`, whatever `warn` is.

- ...:

  Additional arguments unused

- dates:

  character vector of dates to parse for iso8601 components

- regex:

  A regular expression used for parsing parttime strings. Defaults to a
  parser for the ISO8601 standard. Should include named capture groups
  for each datetime field. See Details for more information.

## Value

A matrix of capture fields discovered while parsing CDISC-style
datetimes.

A matrix of capture fields discovered while parsing ISO8601-style
datetimes.

A character matrix of capture fields provided by the provided regular
expression

## Details

`parse_cdisc_datetime()` reads the form the SDTMIG gives for a `--DTC`
value, `YYYY-MM-DDThh:mm:ss(.n+)?(((+|-)hh:mm)|Z)?`. A component that
was not collected is left off the end or, before a component that is
known, written as `-`. A UTC offset is read only after a time, as an
uppercase `Z` or as a sign, hours and minutes with a colon (`+05:30`).
The time must have a known component: an offset after a time that is
unknown throughout (`"2003-12-15T-Z"`) is not parsed.

A value that names no real date-time is not parsed: its row is `NA`
throughout, as for text that does not fit the format, so
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
reports it through `on.na`. That covers a day past the end of its month
(`"2015-02-30"`, or `"2015-02-29"` and `"2015-366"` in a year that is
not a leap year), a UTC offset written in the text that is outside
-12:00 to +14:00, and a `T` with no time after it. Neither parser reads
an hour of 24. A component that is unknown allows whatever it could be:
`"--02-29"` is kept because the year may be a leap year, and
`"2015---31"` because the month may have 31 days. The offset assumed
from `parttime.assume_tz_offset` (see
[parttime_options](https://humanpred.github.io/parttime/reference/parttime_options.md))
is the user's choice and is not checked.

`parse_iso8601_datetime()` reads a `Z` after the time as UTC, and a
lowercase `z` too, which RFC 3339 allows.

It reads a decimal fraction, written with a point or a comma, after the
last time component. A fraction of an hour gives the minute and the
second (`"T08.5"` is 08:30:00) and a fraction of a minute gives the
second (`"T08:30.5"` is 08:30:30), both to the nanosecond. A fraction
with more digits than a number holds, so that it would round up to the
next hour, minute or second (`"T08:30:59.99999999999999999"`), is kept a
nanosecond below it; the CDISC parser does the same for seconds.

It converts a week date such as `"2006-W02-5"` by the ISO 8601 rule:
week 1 is the week that holds 4 January, and weekday 1 is Monday. The
date can fall in the calendar year before or after the year written, so
`"2009-W01-1"` is 29 December 2008. A week that its year does not have
is not parsed: week 00, or week 53 of a year that has 52
(`"2019-W53-1"`). A week with no weekday (`"2005-W13"`) keeps only the
year as written, with a warning, because a partial time cannot hold a
week;
[`as.timespan()`](https://humanpred.github.io/parttime/reference/as.timespan.md)
reads it as the seven days from its Monday.

A format regular expression should separate the components of a valid
datetime string, capturing strings which can be coerced to numeric
values for each of the seven datetime fields:

- `year`

- `month`

- `day`

- `hour`

- `min`

- `sec`

- `tzhour`

## Note

A timespan array is an internal data structure used as the backend
representation of timespan objects. It consists of two parttime-like
matrices (with the addition of an "inclusive" column), one for the
lower- and upper-bounds of the timespan. Collectively, this amounts to a
three dimensional array.

## References

[CDISC SDTMIG
v3.4](https://www.cdisc.org/system/files/members/standard/foundational/SDTMIG_v3.4.pdf)

["ISO_8601" on Wikipedia](https://en.wikipedia.org/wiki/ISO_8601)
