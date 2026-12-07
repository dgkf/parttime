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
* `as.POSIXct()`, `as.POSIXlt()`, `as.Date()`, `as.double()` and `as.numeric()`
  warn when a value is partial, as they were written to: the warning never
  fired.  It names the missing fields and says what the conversion does with
  them (a missing time of day is read as zero; a value with no year, month, day
  or UTC offset converts to `NA`).  `warn = FALSE` turns it off.  A value with
  no year now converts to `NA`, where it gave a date in year 0.  The
  conversions are documented in `?partial_time_conversion`.
* `as.character()`, and so `paste()` and `write.csv()`, write ISO 8601 text
  that `as.parttime()` reads back as the same value: `"2019"`,
  `"2019-03-04T10:30:15.25"`, `"2019-03-04T10:30+05:30"`.  It wrote
  `"2019 +0000"`, which did not parse.  Seconds keep the whole of their
  fraction, the UTC offset is written as `+hh:mm` only when it is not the
  assumed one (as `format()` decides), a field unknown before a known one is
  written in the CDISC form (`"2003---15"`, where the month was dropped), and
  a fractional hour or minute is a clear error.  See
  `?as.character.partial_time` for the values that are written but not read
  back.  `format()` and `print()` share the rule for the offset, which now
  compares an offset with the assumed one in whole minutes, so they hide an
  offset within half a minute of the assumed one.
* `data.frame(t = x)` and `as.data.frame(x)` hold a `partial_time` vector in
  one column, as a tibble does, where they made seven numeric columns
  (`t.year`, `t.month`, ...).  `cbind()` and `merge()` of data frames,
  `df$t <- x`, `write.csv()` and printing the data frame work with the column.
  `summary()` of a `partial_time` vector is new and gives four exact counts
  (`Length`, `Complete`, `Partial`, `NA's`), which `summary()` of the data
  frame shows for the column.  Three base functions do not see the column as
  they saw the seven numeric ones: `na.omit(df)` keeps a row whose partial
  time is missing, without a warning (use `df[!is.na(df$t), ]`), and
  `complete.cases(df)` and `as.matrix(df)` stop (use `!is.na(df$t)`, and
  `df$t <- as.character(df$t)` before `as.matrix()`).  See "In a data frame" in
  `?parttime`.
* `as.parttime()` of a matrix finds the seven field columns by name, so their
  order does not matter: a matrix with `month` before `year` was read with the
  two exchanged.  A matrix that is not numeric, lacks a field, names one twice
  or has another column is an error that says which.  A logical matrix that
  holds only `NA` is still taken as missing values.
* A value that names no real date-time is refused however it is made, where
  only the two text parsers refused it: `parttime(2019, 13)`,
  `parttime(2019, 2, 30)`, a matrix and text read with a custom `format` gave
  values that later stopped `format()`.  Such a value is made `NA` and reported
  through `on.na`, which is a warning by default, as the parsers do.  Refused
  are a month, day, hour, minute or second outside its range, a day past the
  end of its month, a UTC offset outside -12:00 to +14:00 that is not the
  assumed one, a fraction in any field but the seconds, and an infinite field.
  The offset of a `POSIXct` or `POSIXlt` is the one the time zone database
  gives and is kept whatever it is: the local mean time of `Asia/Manila` in
  1800 is 15:56 behind UTC.  `as.POSIXct()` and the other conversions give the
  instant of such a value, where an offset more than 14 hours from UTC gave
  `NA`.  Assigning to a field (`x[, "month"] <- 13`) still carries over into the next
  field.  The warning or error for a refused value, and the one for text that
  did not parse, no longer name the internal call the value passed through.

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
