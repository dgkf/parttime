# parttime (development version)

* The package license changed from MIT to GPL (>= 3). (@dgkf, @billdenney)

* Bill Denney is now the maintainer, and the package moved to
  <https://github.com/humanpred/parttime>. (@billdenney)

* A tibble with a partial time or timespan column prints again with current
  versions of pillar, where it stopped with an error about the defunct
  `subclass` argument of `pillar::new_pillar_shaft()`. pillar 1.4.0 or later is
  now required. (@billdenney)

* Bring the tooling up to date (#59).
* Print an unknown datetime component as `?` rather than as zero (#60).
* Do not count an assumed UTC offset as a recorded value (#61).
* Subtract the UTC offset when converting to GMT (#62).
* Cast Date and POSIXt to a partial time (#65).
* Remove unreachable internal code (#66).
* Convert a negative UTC offset to a date-time (#67).
* Write a UTC offset with one sign and its own hour and minute (#68).
* Do not parse a value that names no real date-time (#69).
* Count a day before the first from the month before (#70).
* Compare partial times as the times they can denote (#71).
* Answer NA when a comparison has a missing value (#72).
* Keep a recorded UTC offset when imputation leaves a value partial (#73).
* Impute the latest time as a whole second (#74).
* The parsers have a "Parsers" section on the reference page, and the
  `format` argument of `as.parttime()` names them and says how to give a
  regular expression of your own (#46).
* A regular expression given as `format` may name only some of the fields,
  which are then unknown, where a pattern with a group that has no name
  stopped with "subscript out of bounds".  Text the strict ISO 8601 parser does
  not read, such as a month or a day written with one digit, is read so:
  `as.parttime(c("2024-7-3", "2022-5"), format =
  "^(?<year>\\d{4})(-(?<month>\\d{1,2})(-(?<day>\\d{1,2}))?)?$")` is
  2024-07-03 and 2022-05.  A pattern that names none of the fields is an error
  of class `parttime_invalid_argument` (#56).
* An ISO 8601 week date with no weekday keeps the fields that all seven days
  of the week share, where it kept only the year as written: `"2009-W02"`
  (5 to 11 January) is 2009-01, `"2005-W13"` (28 March to 3 April) is 2005,
  and `"2009-W01"` (29 December 2008 to 4 January 2009), which has no year in
  common, is `NA`.  One warning, of the class `parttime_week_resolution`,
  names the weeks that keep their shared fields and those made `NA`; the
  option `parttime.as_error` can raise it as an error.  A week date with a
  weekday, and `as.timespan()` of a week, are unchanged (#50).
* `parse_iso8601_datetime()` has the argument `expanded_years`, which
  `as.parttime()` and `as.timespan()` pass on.  With `expanded_years = TRUE` it reads a year
  below 0000 or above 9999 written as ISO 8601 writes an expanded year, with a
  sign and five or six digits (`"+12345"`, `"-12345-06-07"`), in the extended
  form or as a year alone, so years from -999999 to +999999.  By default such a year is a parse failure, as
  before.  A year above 9999 is written with a `+` by `format()`,
  `as.character()` and `print()` (`"+12345"`), so that
  `as.parttime(as.character(x), expanded_years = TRUE)` reads it back, and
  `as.timespan("+10000", expanded_years = TRUE)` the end of the year 9999
  (#49).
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
* `parse_to_parttime_matrix()`, `parse_iso8601_datetime()` and
  `parse_cdisc_datetime()` give a matrix with no rows for an empty vector,
  where they stopped with an error.
* An ISO 8601 week date is converted by the ISO 8601 rule: week 1 is the week
  that holds 4 January and weekday 1 is Monday, so `"2006-W02-5"` is 2006-01-13
  (it was read as 2006-01-12) and `"2009-W01-1"` is 2008-12-29, in the year
  before.  A week that its year does not have is not parsed: week 00, or week
  53 of a year that has 52.  `as.timespan("2005-W13")` is the seven days from
  Monday 2005-03-28, where it started on Sunday 2005-03-27.
* Day 360 of a year is parsed: `"2019-360"` is 2019-12-26, where it was `NA`.
* An ordinal date or a week date in a year before 0000 is converted:
  `"-0044-060"` is 29 February of that year, where it kept only the year.
* A decimal comma is read: `"2011-06-13T08:35:32,123"` has 32.123 seconds,
  where the seconds were lost with a base R warning.
* A fraction of an hour is read as one: `"2011-06-13T08.5"` is 08:30:00, where
  it was read as hour 8 with an unknown minute and 30 seconds.  A fraction of
  an hour or of a minute is resolved to the nanosecond, so `"T08:30.03"` has
  1.8 seconds and not 1.7999999999999998.
* A lowercase `z` after a time is read as UTC, as RFC 3339 allows:
  `"2011-06-13T08:35:32z"` took the assumed offset, or none.
* `parse_cdisc_datetime()` reads a UTC offset or `Z` after a time, in the form
  the SDTMIG gives (`"2003-12-15T13:14:17+05:00"`, `"2003-12-15T13:14:17Z"`),
  where every value with one was `NA`.
* `parse_cdisc_datetime()` gives its missing-in-the-middle warning for every
  value with an unknown component before a known one, such as `"2003---15"`
  and `"2003-12-15T-:15"`, where it warned only when the year was the unknown
  one (`"--12-15"`, which still warns).
* `parse_cdisc_datetime(warn = FALSE)` silences its missing-in-the-middle
  warning, as `warn = FALSE` silences the warning of `parse_iso8601_datetime()`;
  the argument was accepted and ignored.
* An offset with minutes is read after a time that has only an hour:
  `"2015-04-13T10+05:30"` and `"2015-04-13T10.5+05:30"` were `NA`, while
  `"2015-04-13T10+05"` and `"2015-04-13T10:30+05:30"` were parsed.
* `parse_cdisc_datetime()` does not parse an offset written after a time that
  is unknown throughout, such as `"2003-12-15T-Z"`.
* Seconds written with more digits than a number holds no longer round up to
  60: `"2015-04-13T10:30:59.99999999999999999"` is a nanosecond below 60
  seconds, in both parsers.
* A comparison recycles a side of length one, so
  `as.parttime(c("2019", "2021")) < as.parttime("2020")` answers for each
  element where it stopped with "non-conformable arrays".  Lengths that do not
  recycle are an error that gives the two lengths.  The ordering of two
  timespans recycles the same way.
* A partial time compares with a `Date`, a `POSIXct` or `POSIXlt` and a
  character vector on either side, which is read with `as.parttime()` first: a
  `Date` as a day with no time of day, a date-time as the one time it is at its
  own UTC offset.  A bare `NA`, which is logical, compares as a missing value.
  Any other type stops with one error that names it, where every such
  comparison stopped with "'list' object cannot be coerced to type 'double'" or
  a similar message.  That includes a missing number: `x == NA_real_` and
  `x == NA_integer_` are "not defined", as `x == 1` is.
  This uses `chooseOpsMethod()`, so the package now needs R 4.3.0.
* An operator that is not defined for a partial time or a timespan stops once,
  with an error that names the operator and the classes of both operands:
  `x - y`, `x + 1`, `-x`, `diff(x)`, and `==` or any arithmetic on timespans.
  These warned "not defined" and then stopped with an unrelated error.
* `includes()` reads a character vector, a `Date` and a date-time as a partial
  time, so `includes(x, "2019-03")` answers where it stopped, and it has
  methods for a timespan: `includes(timespan("2019-03", "2019-06"), x)` is
  `TRUE` for the values that lie wholly within the timespan.  Both arguments
  are recycled, and a type with no reading as a partial time is an error that
  names it.
* A subset of a comparison, such as `(x < y)[1:2]`, is still a comparison, so
  `possibly()` and `definitely()` apply to it where they stopped with "no
  applicable method".
* Assigning into a comparison, as in `cmp[2] <- TRUE` or `cmp[[2]] <- TRUE`, is
  an error.  It changed the value underneath and not the answers at each
  resolution, so printing, `as.logical()`, `possibly()` and `definitely()` went
  on giving the old answer.  Convert the comparison with `possibly()`,
  `definitely()` or `as.logical()` first.  `ifelse()` assigns into its test, so
  it needs the converted comparison too; it returned an object that printed as
  the comparison.
* `has_partial()` takes a component held in a variable, as in
  `comp <- "month"; has_partial(x, comp)`, which stopped because the name of
  the variable was read in place of its value.  A bare component name such as
  `has_partial(x, month)` is still that component, and `components =` is
  always evaluated.  The bare name is an error when it is ambiguous, which is
  when a variable of that name holds the name of another component, as in
  `month <- "day"` or a function argument or loop variable called `month`:
  write `"month"` for the component or `components = month` for the variable.
* `mday(x) <- value` works for a `partial_time`, as `day(x) <- value` did; it
  stopped for want of a method.
* The replacement accessors (`year(x) <- value`, `month(x) <- value` and the
  others) carry a value outside the range of its field into the fields above,
  as lubridate's do and as `x[, "month"] <- 13` does: `month(x) <- 13` is
  January of the next year, where it stored month 13.  A carry of any length is
  right, such as `day(x) <- 70`.  Assigning `NA` makes the field unknown.  A
  value that is not numeric, not finite, of the wrong length, or fractional for
  a field other than the second is an error, as is a time zone name given to
  `tz(x) <- value`, which takes minutes.
* A lubridate period can be added to a `partial_time` and subtracted from one:
  `x + days(1)`, `days(1) + x` and `x - days(1)`, for one period or a vector of
  them.  Adding always stopped ("replacement has length zero") and the other
  two forms had no method.  Each field of the period goes to the same field of
  the value; an unknown field stays unknown, a sum out of range carries over,
  and a missing period gives a missing value, where it gave the value back
  unchanged.
* A field out of range is carried over exactly however far it goes, wherever
  the package does it: assignment into a field (`x[, "day"] <- 70`), the
  replacement accessors, period arithmetic and `to_gmt()`.  A day was taken no
  further than the month beside its own, so `x[, "day"] <- 70` on the 2nd of
  January gave the 8th of March (now the 11th) and `x[, "day"] <- 60` gave the
  29th of February 2019 (now the 1st of March).  A value too large to carry
  exactly, beyond `2^52` in size, is an error.
* Carrying over keeps the known fields of a value that has an unknown field
  above them, such as `"2003-12--T13:15:17"` or `"2003-12-15T13:-:17"`: the
  unknown field takes the carry and stays unknown, and each known field keeps
  its own remainder.  Such a value lost every field below the unknown one, for
  example its time of day in `to_gmt()`.
* The `tz` argument of `impute_time()` and the functions beside it is read as
  the option `parttime.assume_tz_offset` is.  It keeps the minutes of an
  offset, where `"+0530"` imputed +05:00 and `"-0530"` imputed -06:00.  A time
  zone name is an error, where it was read as the offset that zone had on
  1970-01-01, and so is a bare number as text such as `"5"`, where it was read
  as five minutes.  Both the argument and the option now also take `"Z"`,
  `"+HH:MM"` and `"+HH"`.
* `impute_time_min()` and `impute_time_max()` give the earliest and the latest
  time of a value whose UTC offset is unknown: the minimum imputes +14:00 and
  the maximum -12:00, where they imputed the reverse and the maximum could
  come before the minimum.  They, and `impute_time_mid()`, impute their `tz`
  for an unknown offset whatever offset `parttime.assume_tz_offset` assumes.
* `to_gmt()` returns a value whose UTC offset is unknown as it is, where it
  removed the hour, minute and second and labelled the value +00:00.  A
  missing value is returned as it is too, with no offset, where it came back
  labelled +00:00.
* `impute_time(res = )` and the functions beside it stop with an error for a
  resolution that is not a field, such as `"week"`, where they imputed every
  field.
* A `POSIXct` given to `impute_time()` as the time to impute from keeps its
  time of day and its UTC offset.  It was read through `as.character()`, which
  writes midnight as a date alone, so only the date was imputed, and the
  offset was lost.  A value of a type that `as.parttime()` does not convert,
  such as a number, is now an error, where it was read as text.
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
  other arguments with `as.parttime()` first.  The first argument must be a
  partial time, since `pmax("2020", x)` returns a list without a warning, as it
  did before.  See "Elementwise extremes" in `?max.partial_time`.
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
* parttime requires vctrs 0.5.0 or later, where it asked for 0.2.0.  Assignment
  with `x[i] <- value` needs `vctrs::vec_as_location(missing = "error")` to
  refuse every form of `NA` index, ordering needs `vctrs::vec_order()` to
  use the comparison proxy of the class, and the tests use
  `vctrs::vec_detect_missing()`.  The tests need testthat 3.1.5 or later.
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
* The header printed above a `partial_time` vector shows the UTC offset when
  every element that is not missing has the same known one: `Z` for UTC, and
  otherwise the offset as `format()` writes it, such as `+05:30`.  It shows
  `+tz` when the offsets differ or any is unknown.  It showed `+tz` always.
* `format()` writes or leaves out the UTC offset of an element on that
  element's own value.  A vector whose offsets were all zero was written
  without them even when zero was not the assumed offset, so the text read
  back as a different value.  A value with no time of day that is written with
  its offset is not read back at all: `as.parttime()` gives `NA` for a year, a
  month or a date such as `"2020+05:30"` or `"2020-03-04+00:00"`, because
  ISO 8601 has an offset only after a time.  `?format.partial_time` says so.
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
  given where `TRUE` or `FALSE` was wanted was taken as `FALSE`.  `ifelse()`
  with a partial time as its test is an error for that reason, where it chose
  by which values were missing; write `ifelse(is.na(x), ...)` for that.
* Printing a `partial_time` or a `timespan` vector longer than
  `getOption("max.print")` stops at that many elements.  It printed every
  element and then said that some had been left out.  The line that says how
  many were left out ends with a newline, so what is printed next starts on
  its own line.
* The methods of the internal generic `minimally_increment()` for a
  `partial_time` and for a matrix are registered as S3 methods.  They were
  found only because the generic is called from inside the package, and
  roxygen2 warned of them on every run.  Nothing that a user calls changes.
* `as.parttime(NA)`, and assigning `NA` into a `partial_time`, give a missing
  value with no UTC offset, as `c(x, NA)`, `vctrs::vec_init()` and
  `dplyr::bind_rows()` already did.  It carried the assumed offset.
* The package states that it needs lubridate 1.7.0, the first version whose
  `wday()` takes the `week_start` that reading an ISO 8601 week date uses.
* Attaching `parttime` no longer exports its own `start()` or `end()` generics
  and therefore no longer masks `stats::start()` and `stats::end()` for `ts`
  and other objects; `start()` and `end()` methods for `timespan` objects are
  registered directly on `stats::start` and `stats::end`.
* `impute_time()` and the functions beside it no longer erase recorded fields
  when `tz = NA` is supplied.
* Assigning a `partial_time` cast from an unnamed matrix into another
  `partial_time` (`x[i] <- v`, `x[[i]] <- v`, `pmax()`, `pmin()`) no longer
  errors with `"replacement has length zero"`.
* Parse-failure warnings with strings longer than the console width no longer
  crash when formatting examples.
* `to_gmt()` computes offset shifts in whole minutes rather than floating-point
  hour remainders, avoiding off-by-one-minute results for offsets such as
  `+05:10`.
* `parttime(NA)` and any `partial_time` row with no date or time field carry no
  UTC offset, making them identical to `as.parttime(NA_character_)` and
  recognized as missing by `vctrs::vec_detect_missing()`, `dplyr::coalesce()`,
  and `includes()`.
* `impute_time()` with named field arguments in `...` now honors `tz` when
  `tzhour` is omitted, and validates those field arguments for type and range
  with a classed error naming the offending field.
* `impute_time()` on a matrix now delegates to the `partial_time` method,
  handling multi-row `time`, `res`, named field arguments, month-end day
  normalization, and preserving all-`NA` rows.
* `vctrs::vec_cast()`, `vctrs::vec_ptype2()`, `vctrs::vec_c()`, and `c()` now
  support `POSIXlt` alongside `Date` and `POSIXct`.
* `reflow_fields()` and replacement accessors such as `second(x) <- ...` keep
  seconds in `[0, 60)` instead of producing `60` for tiny negative
  floating-point values near zero.
* Basic-format ISO 8601 parsing no longer allows fractional time digits to
  backtrack into seconds, refusing strings such as `"20190101T1230.545.12"`.
* `format.timespan()` now forwards `verbose` and `...` (including `tz`) to the
  bound formatter.
* `as.parttime()` now honors `on.na` for `POSIXct`, `POSIXlt`, and `Date`
  inputs as well as character and matrix inputs.
* `parttime()` now rejects non-numeric field arguments (such as factors,
  non-`NA` logicals, `Date` objects, lists, and character vectors) with a
  classed error naming the field.
* ISO 8601 parsing now requires whitespace separating date and time to be
  followed by a digit, refusing strings such as `"2019-01-01 +05:00"`,
  `"2019-01-01 Z"`, `"2019-01-01 "`, and `"2005-W13 "` consistently in
  `as.parttime()` and `as.timespan()`.
* Field assignment `x[i, j] <- value` (with `reflow = TRUE` or `FALSE`) now
  rejects non-numeric `value` with a classed error instead of coercing the
  internal field matrix to character.
* Replacement accessors (`year(x) <- value`, etc.) now use the same numeric
  field check as `parttime()` and `x[i, j] <- value`, raising
  `parttime_invalid_field_type` for non-numeric inputs while accepting numeric
  objects such as `I(2019)`.
* Assigning `NA` to the last remaining date or time field via a replacement
  accessor (`year(x) <- NA`) or matrix field assignment (`x[1, "year"] <- NA`)
  now clears `tzhour` so the resulting value is wholly missing and detected by
  `vctrs::vec_detect_missing()`.
* `tz()` now converts stored UTC offsets to whole minutes consistently with
  `to_gmt()` and formatting, avoiding floating-point drift for fractional-hour
  offsets such as `+05:10`.
* `year()`, `month()`, `mday()`, `day()`, `hour()`, `minute()`, `second()`,
  `tz()`, `mday<-` and `tz<-` pass any object other than a partial time to the
  lubridate function of the same name, so `year(Sys.Date())` works when
  parttime is attached after lubridate, where it stopped with "no applicable
  method".  Arguments such as `month(x, label = TRUE)` are passed on for
  those objects; for a partial time an argument beyond `x` is an error of class
  `parttime_invalid_argument`.  A timespan still has no accessor, to read or to
  replace a field, and now says so with an error of class
  `parttime_timespan_unsupported`.
* `format(x, tz = )` takes a single `TRUE` or `FALSE`, and stops with an error
  of class `parttime_invalid_argument` for anything else, where `NA` stopped
  with an unrelated error, text wrote `"NA"` in place of every offset, and a
  vector was matched to the elements out of step where `x` had a missing value.
* `as.POSIXct()`, `as.POSIXlt()`, `as.Date()` and `as.double()` convert a value
  in a year before 0000 or after 9999 to its instant, where it gave `NA` with
  no warning.  The `...` of these conversions is documented as ignored: it was
  passed to `strptime()`, which takes no further arguments.
* `impute_time()` keeps 29 February of an unknown year, where it changed the
  day to the 28th, as in `impute_time(parttime(NA, 2, 29), hour = 10)`.
* Adding or subtracting a missing lubridate period gives a value that is wholly
  missing, its UTC offset included, so `vctrs::vec_detect_missing()` and
  `dplyr::coalesce()` treat it as missing.  It kept the offset.
* `definitely()`, `possibly()` and `as.logical()` of a comparison take one
  resolution, a field name or a whole column number, and stop with an error of
  class `parttime_invalid_argument` for anything else.  Two names or none
  stopped with an unrelated error, and `by = 1.5` was read as column 1.
* `as.parttime()` and `as.timespan()` refuse a list, as they refused
  `list("2019")`, where `list(NA)` and `list()` became a missing or an empty
  value.
* `as.POSIXct()`, `as.POSIXlt()`, `as.Date()` and `as.double()` keep the
  whole fraction of a second, where they rounded it to the millisecond.
  `"2024-03-10T23:59:59.9996Z"` converts to the last millisecond of 10 March
  and `as.Date()` gives `2024-03-10`, where both were in 11 March.
* `as.Date()` of a value with a date and no time of day gives the date
  written, whatever its UTC offset and whether or not it has one, without a
  warning.  It gave the date of midnight at that offset, which was the day
  before for an offset ahead of `tz` (`"2019-03-04"` at +05:30 gave
  `2019-03-03`), and `NA` with a warning for a value with no offset.
* An open end of a timespan prints as `..`, as ISO 8601-2 writes it:
  `timespan("2019", NA)` prints `[2019 — ..)`, where it printed
  `[2019 — ????-??-?? ??:??:??)` even with `verbose = FALSE`.
* `is.timespan()` is deprecated and will be removed in a future release: use
  `is_timespan()`.  It masks `lubridate::is.timespan()`, which asks whether an
  object is a lubridate duration, period or interval, so its answer depended on
  which package was attached last.  Each call now warns with a warning of
  class `parttime_deprecated`.
* `sort()`, `order()`, `xtfrm()`, `rank()`, `is.unsorted()`, `min()`,
  `max()` and `range()` of a `timespan` vector are errors of class `parttime_timespan_unsupported`,
  as is `vctrs::vec_compare()`.  Timespans can overlap and have no one order;
  `sort()` returned an empty vector and `min()` an arbitrary element.  Order
  timespans by `start()` or `end()`.
* Timespans have `==` and `!=`: two timespans are equal when they are the
  same interval, with the same start and end, each included or excluded
  alike, and an open end equal only to another open end.  The answer is `NA`
  where an unknown UTC offset or year decides it, and `definitely()` and
  `possibly()` read it at each field with `by`.  As with `<`, both sides must
  be timespans.  `unique()`, `duplicated()`, `match()`, `%in%` and
  `vctrs::vec_equal()` find identical records instead, and vctrs orders the
  records by their start and then their end, so dplyr's `distinct()`, joins
  and `arrange()` work on a timespan column; `?timespan_identity` and
  `?timespan_order` say how these differ from `==` and `<`.
* An operator that a class does not define stops with an error of class
  `parttime_undefined_op`.
* An empty timespan, such as `timespan(t, t)` with its end excluded, compares
  at its one bound: `<` with `timespan(t, t, c(TRUE, TRUE))` is `FALSE` at
  every resolution, where it could be `TRUE` by year.
* The `impute_time_min()`, `impute_time_max()` and `impute_time_mid()`
  families stop with an error of class `parttime_invalid_argument` when given
  a `time`, as they impute from their own.
* `to_gmt()` of a vector in which a value of unknown year carries into
  another day no longer stops with "row names contain missing values".
* `to_gmt()` leaves a value that stops before the fields its offset moves at
  its own offset, as it leaves a value whose offset is unknown.
  `"2020-01-01T10+05:30"` lies between 04:30 and 05:30 in UTC and has no single
  UTC hour; it was given hour 05.  A date with an offset other than zero has no
  single UTC date, and was given offset zero with its date unchanged.
  `sort()`, `order()`, `min()`, `max()` and `range()` place such values as
  before.
* Imputation never changes a recorded day.  `impute_time_max()` of 29 February
  of an unknown year gives 9996-02-29, where it gave 9999-02-28, and
  `impute_date_mid()` of the 31st of an unknown month gives 31 July, where it
  gave 30 June.  An imputation from any other `time`, or from fields given in
  `...`, that would leave a recorded day in a month without it is an error of
  class `parttime_impute_day_conflict`, where the day was clamped to the end of
  the month.  The end of the timespan of 29 February of an unknown year is in
  9996, where it was 9999-03-02.
* In `<`, `<=`, `>`, `>=` and `==`, an unknown year can be any year and an
  open end of a timespan reaches before or after any time.  They stood for the
  years 0000 and 9999, so `parttime(month = 3) < parttime(-1, 1, 1)` was
  `FALSE`, and `as.timespan("-0044-03-15") < timespan(NA, "2015")` was `TRUE`
  where `includes()` finds it inside; both are now `NA`.  An end given
  explicitly is a bound whatever its year, so `timespan(NA, "9999")` is
  before year 10001; only the end that `as.timespan()` gives a value whose
  year is unknown is open, which a timespan records in its new
  `tmspn_open_end` field.
* `includes()` treats the ends of a timespan as the comparisons do: a start
  or end whose year is unknown, and the end of the timespan of a value whose
  year is unknown, are unbounded.  `timespan(parttime(NA, 3, 1), "2020")`
  includes `"-0044-03-15"`, and `timespan("2000", "9999")` does not include
  `parttime(NA, 3, 1)`; an unknown year stood for 0000 to 9999.
* `==` and `!=` at a field resolution (`definitely(x == y, by = "year")`) treat
  as uncertain every field that an unknown UTC offset, anything from -12:00 to
  +14:00, can change.  Only the last known field was, so 1 January 2019 with
  an unknown offset was definitely in the same year as itself while 2019 was
  not; both are now uncertain, and 15 June 2019 is still definitely in June.
* `<`, `<=`, `>` and `>=` answer at a field resolution
  (`definitely(x < y, by = "year")`) by comparing the two values truncated to
  that field.  `"2019" < "2020"` was `NA` by year and is now `TRUE`, and
  `"2019-05" < "2019-06"` was `NA` by month and is now `TRUE` (and `FALSE` by
  year).  The help of `definitely()` says what `by` means for each operator.
* `coarsest_unknown()` gives the coarsest date or time field of each value
  that is not known, the field an imputation starts from.  Its help shows how
  to derive the CDISC date and time imputation flags (--DTF, --TMF) from it.
* Every `impute_*()` function takes `up_to`, the coarsest field it imputes:
  `impute_date_min(x, up_to = "day")` imputes the day only, and gives `NA`
  where the year or the month is unknown.  The default, `"year"`, imputes
  every field, as before.
* `impute_time_min()` and `impute_date_min()` take `not_before`, and
  `impute_time_max()` and `impute_date_max()` take `not_after`: the earliest
  (latest) time the known fields allow that is not before (after) the bound,
  such as an event imputed to no earlier than a first dose.  A bound never
  changes a known field, is set aside where the value cannot meet it, and
  gives an unknown year.  It is a `POSIXct`, a `Date` or a `partial_time`
  known to the second.
* `impute_time_mid()` and `impute_date_mid()` changed: they now give the time
  nearest the middle of the timespan a value denotes, where they gave the
  fields of 15 June at 12:30:30.  `"2019"` was 15 June 2019 at 12:30:30 and
  is now 2 July 2019 at 12:00:00; `"2019-02"` was 15 February at 12:30:30
  and is now 15 February at 00:00:00; `"2019-04"` is now 16 April at
  00:00:00; a known date was imputed 12:30:30 and is now 12:00:00.  A known
  day of an unknown month moves too: the 30th of an unknown month of 2020
  was 30 June and is now 30 July, as the 30ths of 2020 run from 30 January
  to 30 December, whose middle is 16 July.  They take `not_before` and
  `not_after`, which move the middle into the bounds and supply an unknown
  year.  A `not_before` later than `not_after` is an error; a bound the value
  cannot meet is set aside, and both are where each is met alone but not
  together.
* `impute_time_min()`, `impute_time_max()`, `impute_time_mid()` and their
  `impute_date_*()` forms warn, with class `parttime_impute_unknown_year`,
  when they give an unknown year its placeholder (0000 or 9999), once per
  call with the number of values.  The new option `parttime.as_error`, a
  character vector of condition classes, raises such warnings as errors of
  the same class.  It may name only parttime's warning classes; anything else
  is an error of class `parttime_invalid_argument` from `as.parttime()`,
  `as.timespan()` and the imputation functions.
* The warning that values could not be parsed is now two classed warnings:
  `parttime_impossible_date` for a value read and judged to name no real
  date-time (`"2021-02-29"`, a week its year does not have, an offset with
  no time), which `parttime()` and the casts from fields raise too, and
  `parttime_parse_failure` for text no parser read, including a component
  out of its range such as `"2020-13"` or `"T25:00"`.  `on.na = "error"`
  raises them as errors of the same class, and `parttime.as_error` can too.
  The parsers mark the values they judged impossible in the attribute
  `impossible` of the matrix they return.
* `parse_cdisc_datetime()`, and so `as.parttime(format = parse_cdisc_datetime)`,
  no longer warns that "Missing-in-the-middle datetime handling is
  experimental" for a value with an unknown field before a known one, such as
  `"2019---07"` or `"2003-12-15T13:-:17"`.  Such values are read, written,
  printed and read back as any other.
* `format()` and `print()` of partial times that are all missing no longer
  fail with `verbose = TRUE` (or the option `parttime.print_verbose`).
* The `tz` of `impute_time()` and every `impute_*()` function takes a time
  zone name from `OlsonNames()`, one for all values or one for each, mixed
  with offsets and `NA`.  Each value takes the offset its zone has at the
  value's imputed local date-time, so daylight saving time and historical
  changes come out right: `"America/New_York"` gives -04:00 in June 2001
  and -05:00 in January, and `"Pacific/Apia"` +13:00 in 2026.  A local time
  a zone skips takes the offset after the change, and one it shows twice an
  unknown offset.  An unknown name is an error of class
  `parttime_invalid_argument`, as is now every refused `tz` and
  `parttime.assume_tz_offset`.  The option still refuses zone names: they
  work for the `tz` of imputation only (thanks to @M-Colley, #92).
* `impute_time_min()`, `impute_time_max()`, `impute_time_mid()` and the
  `impute_date_*()` functions now give an error of class
  `parttime_invalid_argument` for a field or any other argument in `...`, which
  they used to ignore: `impute_time_min(x, month = 4)` imputed January.  Use
  `impute_time()` to impute given fields.  `impute_time()` given neither a
  `time` nor a field gives an error of the same class in place of R's error
  for a missing argument.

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
