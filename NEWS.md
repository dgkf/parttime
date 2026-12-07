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
* `rep()` of a partial time repeats as base R does: `rep(x, 2)` repeats the
  whole vector, where it repeated each element, and `times` takes one count per
  element.
* `head()` and `tail()` of a partial time work.  They stopped because `dim()`
  gave the length, which made a partial time look like an array to base R.
  `dim()` now gives `NULL`, as for any other vector, so `nrow()` does too; use
  `length()`.
* `x[] <- value` assigns every element of a partial time, where it stopped.
  `x[i] <- value` reads `i` as `x[i]` does, so an index that is missing, is a
  negative position past the end, or is a logical vector of another length is
  an error.  A positive position past the end lengthens the vector, as it does
  for a base R vector, with missing values in between, so `rbind()` of data
  frames that hold a partial time column works.  Reading or assigning a field
  of an empty vector, `x[, "month"]`, works.
* `max()` and `min()` of one partial time with `na.rm = TRUE` return it, where
  they stopped.  Of no values, or of only missing values with `na.rm = TRUE`,
  they return a missing value with a warning, where they stopped; base R gives
  an infinite `Date` in that case, which a partial time cannot hold.  Values
  that agree in every field they share no longer stop `na.rm = TRUE`.
* `sort()`, `order()`, `min()`, `max()` and `range()` place a partial time by
  the time it denotes, in UTC, where they compared the fields as written:
  `10:00+05:00` now sorts before `08:00Z`, and for values with every field
  known they agree with `<`.  A partial value with an offset other than zero
  can still be placed otherwise than `<` finds, because only its known fields
  are converted: one with no time of day, and one with its hour known and its
  minute unknown at an offset that has minutes.
  `vctrs::vec_order()`, `vctrs::vec_sort()` and `dplyr::arrange()` use the same
  key.  A value with an unknown offset is placed as written.  Values at the
  same time share a rank, so `order(x, y)` goes on to `y` for them.  `range()`
  has a method and returns `min()` then `max()`.  See `?xtfrm.partial_time`.
* `parttime::pmax()` and `parttime::pmin()` no longer exist, so attaching the
  package no longer masks base R's for every class.  `base::pmax()` and
  `base::pmin()` work on a partial time and are what `pmax(x, y)` now calls:
  they recycle, treat a missing value as for any vector, and follow the UTC
  offset as `<` does.  Two things differ from the removed functions.  Where
  `<` cannot say which value is the earlier (`"2017"` and `"2017-01"`), the
  value of the first argument is kept, where the less complete one was
  returned; and `na.rm = TRUE` concerns wholly missing values only, where it
  also made the more complete value win.  Give them partial times: convert
  other arguments with `as.parttime()` first.  A `Date` or a `POSIXct` argument
  stops with "'list' object cannot be coerced to type 'double'", where the
  removed functions converted it; and the first argument must be a partial
  time, since `pmax("2020", x)` returns a list without a warning, as it did
  before.  See "Elementwise extremes" in `?max.partial_time`.
* The help for `max()` and `min()` says what they return for partial values
  (an unknown field is a missing value, so without `na.rm` the value that says
  least wins among those level so far), and its example runs.
* A partial time combines with a `Date` or a `POSIXct` into a partial time,
  where `c(x, as.Date("2020-01-01"))` stopped.  The other values are converted
  as `as.parttime()` converts them.  This holds for `c()` when its first
  argument is a partial time, and in any order for `vctrs::vec_c()`,
  `dplyr::bind_rows()`, `dplyr::if_else()`, `dplyr::coalesce()` and joins.  See
  `?vec_ptype2.partial_time`.
* `c(x, "2020")` works when `x` is a partial time, where it stopped: `c()`
  converts text with `as.parttime()`, which warns of text it cannot parse and
  gives a missing value for it.  Text has no common type with a partial time,
  so `vctrs::vec_c()`, `dplyr::bind_rows()`, `dplyr::if_else()`,
  `dplyr::coalesce()` and joins still refuse the combination, as before:
  otherwise a text column would be read as dates, and a join would match text
  that does not parse to a missing key.  Convert text with `as.parttime()`
  first.
* parttime requires vctrs 0.4.0 or later, where it asked for 0.2.0.  Assignment
  with `x[i] <- value` needs `vctrs::vec_as_location(missing = "error")` to
  refuse every form of `NA` index, and ordering needs `vctrs::vec_order()` to
  use the comparison proxy of the class.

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
