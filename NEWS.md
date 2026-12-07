# parttime 0.1.2.9000

The `dev` branch of `billdenney/parttime`: `dgkf/parttime` main at 0.1.2 with
the pull requests open there merged in, so that packages can depend on the
fixes before they are released.  Each line is one pull request to
`dgkf/parttime`.

* Bring the tooling up to date (pull request 59).
* Print an unknown datetime component as `?` rather than as zero (pull request 60).
* Do not count an assumed UTC offset as a recorded value (pull request 61).
* Subtract the UTC offset when converting to GMT (pull request 62).
* Cast Date and POSIXt to a partial time (pull request 65).
* Remove unreachable internal code (pull request 66).
* Convert a negative UTC offset to a date-time (pull request 67).
* Write a UTC offset with one sign and its own hour and minute (pull request 68).
* Do not parse a value that names no real date-time (pull request 69).
* Count a day before the first from the month before (pull request 70).
* Compare partial times as the times they can denote (pull request 71).
* Answer NA when a comparison has a missing value (pull request 72).
* Keep a recorded UTC offset when imputation leaves a value partial (pull request 73).
* Impute the latest time as a whole second (pull request 74).

Changes on `dev` that are not yet a pull request to `dgkf/parttime`:

* A value recorded without a UTC offset is assumed to be in UTC without the
  package setting an option or printing a message when it loads, so a script
  gives the same result in any time zone.  The option
  `parttime.assume_tz_offset` still sets another fixed offset, or `NA` to assume
  nothing, and is documented in `?parttime_options`.  Unset (`NULL`) now means
  UTC where it meant that nothing was assumed, and it is what
  `getOption("parttime.assume_tz_offset")` gives after loading, where that gave
  0.  A time zone name in the option
  is an error, where it was read as the offset that zone had on 1970-01-01;
  handling of time zones is planned.
* A tibble with a `partial_time` or a `timespan` column prints again.  The
  columns were built with an argument that pillar has since made an error.
  parttime now requires pillar 1.4.0 or later, the version that introduced the
  argument used in its place.
* The header printed above a `partial_time` vector shows the UTC offset when
  every element that is not missing has the same known one: `Z` for UTC, and
  otherwise the offset as `format()` writes it, such as `+05:30`.  It shows
  `+tz` when the offsets differ or any is unknown.  It showed `+tz` always.
* `format()` writes or leaves out the UTC offset of an element on that
  element's own value.  A vector whose offsets were all zero was written
  without them even when zero was not the assumed offset, so the text read
  back as a different value.
* `format()` and printing show the second a value is in: 59.9996 seconds is
  written as `59.999`, truncated to the milliseconds shown, where it was written
  as `59.000`.  A year before 0000 is written with its sign and four digits as
  ISO 8601 has it, `-0044`, where it was `-044`; `as.parttime()` reads that text
  back as the same year.
* `timespan(inclusive = )` reads a matrix with one row for each timespan and a
  column for the start and for the end, as its help says.  It read the matrix
  by column, so two timespans given `(TRUE, FALSE)` each came out closed at
  both ends and open at both ends.  A matrix arranged with one column for each
  timespan, which gave the intended result before, must now be transposed.
  `inclusive` of any other shape, or with a missing value, is an error.
* `as.timespan()` accepts the `format` argument in its help, which was refused
  as an unused argument, and its help now describes it: a function that reads
  text as timespans.  `as.timespan(NA)` is a missing timespan where it was a
  malformed object, a timespan is returned as it is where that was an error,
  no elements give an empty timespan where character input stopped, and a
  number that is not the array inside a timespan is refused where it made an
  object that could not be printed.
* `as.timespan()` casts a `Date`, a `POSIXct` and a `POSIXlt`, by way of
  `as.parttime()`: a `Date` is the whole of its day and a date-time is the one
  time it names.  They were refused.
* `as.timespan()` warns when text cannot be read, as `as.parttime()` does and
  with the same message, and takes the same `on.na` argument to make that an
  error or to silence it.  Such text, for example the interval
  `"2003-12-15T10:00/2003-12-15T10:30"` or an empty string, became a missing
  timespan without a word.  An `on.na` that is not one of the documented
  values is now an error in both functions whether or not a value fails.
* `timespan()` refuses an end that is before its start, such as
  `timespan("2020", "2019")`, which it accepted.  The two are compared as
  partial times are with `<`, so only an end that is before the start for every
  time the two can denote is refused: `timespan("2019-06", "2019")` and a
  timespan with a missing start or end are kept.
* A `partial_time` cannot be cast to a logical: `vctrs::vec_cast(x, logical())`
  and `as.logical(x)` are errors.  They returned `is.na(x)`, so a partial time
  given where `TRUE` or `FALSE` was wanted was taken as `FALSE`.
* Printing a `partial_time` or a `timespan` vector longer than
  `getOption("max.print")` stops at that many elements.  It printed every
  element and then said that some had been left out.

# parttime 0.1.2

* Minor updates to documentation to handle new `R CMD check` `NOTE`s. 

# parttime 0.1.1

* Update formals for `vctrs` generic methods to reflect changes in the `vctrs`
  package.

# parttime 0.1.0

* Reworked `pmax` and `pmin` handling to address edge case failure modes.
  Performance may be impacted. If you identify performance regressions that
  impact your work, please file a ticket. (#35, @dgkf)

* Renamed `parse_iso8601` to `parse_iso8601_datetime` to prepare for
  introduction of an alternative parser for iso8601 timespans. (#38, @dgkf)

* New format added for CDISC-style datetime strings. Can be used via
  `as.parttime(..., format = parse_cdisc_datetime)`. (#38, @dgkf)

* `as.parttime` will now, by default, show warnings when some strings fail to
  parse into the provided format. Behavior can be configured using the new
  `on.na` parameter. (#36, @dgkf)

* extends `lubridate`-style accessor and assignment helpers, such as `year()`
  and `year()<-`. Unfortuntely, many are provided as S4 generics, and may be
  masked by other packages that extend these generics. Some generic-like
  functions are provided only as non-generic forms in `lubridate` and will
  always be masked, such as `tz()`. (#14, @dgkf).

* added `format` parameter to `as.parttime`, allowing for custom regular
  expressions or functions to be used to parse non-iso formats. If other
  established standards are regularly needeed, they could be included with the
  package. (#13, @dgkf)

* added `res` ("resolution") parameter to the `impute_*` family of functions,
  allowing for only some field up until the provided resolution to be imputed.
  With this, also added `impute_date_*` alternatives which default to imputing
  to a `"day"` resolution. (#12, @dgkf)

* rename `is_partial_*` to `has_partial_*` to avoid ambiguity with class checks

* removed some deprecated `pillar` interfaces

* bring package up-to-speed with `vctrs` package changes from last few years

* fixed subset assignment operators [<- and [[<- 

* improved imputation as to not introduce dates that aren't viable for the given
  month

# parttime 0.0.1

* initial release including loose parsing of ISO 8601 datetime formats using
parsedate

* tibble column formatting using pillar

* coersion to and from POSIX, Date and character
