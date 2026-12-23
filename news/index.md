# Changelog

## parttime (development version)

- The package license changed from MIT to GPL (\>= 3).
  ([@dgkf](https://github.com/dgkf),
  [@billdenney](https://github.com/billdenney))

- Bill Denney is now the maintainer, and the package moved to
  <https://github.com/humanpred/parttime>.
  ([@billdenney](https://github.com/billdenney))

- A tibble with a partial time or timespan column prints again with
  current versions of pillar, where it stopped with an error about the
  defunct `subclass` argument of
  [`pillar::new_pillar_shaft()`](https://pillar.r-lib.org/reference/new_pillar_shaft.html).
  pillar 1.4.0 or later is now required.
  ([@billdenney](https://github.com/billdenney))

- Bring the tooling up to date
  ([\#59](https://github.com/humanpred/parttime/issues/59)).

- Print an unknown datetime component as `?` rather than as zero
  ([\#60](https://github.com/humanpred/parttime/issues/60)).

- Do not count an assumed UTC offset as a recorded value
  ([\#61](https://github.com/humanpred/parttime/issues/61)).

- Subtract the UTC offset when converting to GMT
  ([\#62](https://github.com/humanpred/parttime/issues/62)).

- Cast Date and POSIXt to a partial time
  ([\#65](https://github.com/humanpred/parttime/issues/65)).

- Remove unreachable internal code
  ([\#66](https://github.com/humanpred/parttime/issues/66)).

- Convert a negative UTC offset to a date-time
  ([\#67](https://github.com/humanpred/parttime/issues/67)).

- Write a UTC offset with one sign and its own hour and minute
  ([\#68](https://github.com/humanpred/parttime/issues/68)).

- Do not parse a value that names no real date-time
  ([\#69](https://github.com/humanpred/parttime/issues/69)).

- Count a day before the first from the month before
  ([\#70](https://github.com/humanpred/parttime/issues/70)).

- Compare partial times as the times they can denote
  ([\#71](https://github.com/humanpred/parttime/issues/71)).

- Answer NA when a comparison has a missing value
  ([\#72](https://github.com/humanpred/parttime/issues/72)).

- Keep a recorded UTC offset when imputation leaves a value partial
  ([\#73](https://github.com/humanpred/parttime/issues/73)).

- Impute the latest time as a whole second
  ([\#74](https://github.com/humanpred/parttime/issues/74)).

- A value recorded without a UTC offset is assumed to be in UTC without
  the package setting an option or printing a message when it loads, so
  a script gives the same result in any time zone. The option
  `parttime.assume_tz_offset` still sets another fixed offset, or `NA`
  to assume nothing, and is documented in
  [`?parttime_options`](https://humanpred.github.io/parttime/reference/parttime_options.md).
  Unset (`NULL`) now means UTC where it meant that nothing was assumed,
  and it is what `getOption("parttime.assume_tz_offset")` gives after
  loading, where that gave

  0.  A time zone name in the option is an error, where it was read as
      the offset that zone had on 1970-01-01; handling of time zones is
      planned.

- [`parse_to_parttime_matrix()`](https://humanpred.github.io/parttime/reference/parse_parttime.md),
  [`parse_iso8601_datetime()`](https://humanpred.github.io/parttime/reference/parse_parttime.md)
  and
  [`parse_cdisc_datetime()`](https://humanpred.github.io/parttime/reference/parse_parttime.md)
  give a matrix with no rows for an empty vector, where they stopped
  with an error.

- An ISO 8601 week date is converted by the ISO 8601 rule: week 1 is the
  week that holds 4 January and weekday 1 is Monday, so `"2006-W02-5"`
  is 2006-01-13 (it was read as 2006-01-12) and `"2009-W01-1"` is
  2008-12-29, in the year before. A week that its year does not have is
  not parsed: week 00, or week 53 of a year that has 52.
  `as.timespan("2005-W13")` is the seven days from Monday 2005-03-28,
  where it started on Sunday 2005-03-27.

- Day 360 of a year is parsed: `"2019-360"` is 2019-12-26, where it was
  `NA`.

- An ordinal date or a week date in a year before 0000 is converted:
  `"-0044-060"` is 29 February of that year, where it kept only the
  year.

- A decimal comma is read: `"2011-06-13T08:35:32,123"` has 32.123
  seconds, where the seconds were lost with a base R warning.

- A fraction of an hour is read as one: `"2011-06-13T08.5"` is 08:30:00,
  where it was read as hour 8 with an unknown minute and 30 seconds. A
  fraction of an hour or of a minute is resolved to the nanosecond, so
  `"T08:30.03"` has 1.8 seconds and not 1.7999999999999998.

- A lowercase `z` after a time is read as UTC, as RFC 3339 allows:
  `"2011-06-13T08:35:32z"` took the assumed offset, or none.

- [`parse_cdisc_datetime()`](https://humanpred.github.io/parttime/reference/parse_parttime.md)
  reads a UTC offset or `Z` after a time, in the form the SDTMIG gives
  (`"2003-12-15T13:14:17+05:00"`, `"2003-12-15T13:14:17Z"`), where every
  value with one was `NA`.

- [`parse_cdisc_datetime()`](https://humanpred.github.io/parttime/reference/parse_parttime.md)
  gives its missing-in-the-middle warning for every value with an
  unknown component before a known one, such as `"2003---15"` and
  `"2003-12-15T-:15"`, where it warned only when the year was the
  unknown one (`"--12-15"`, which still warns).

- `parse_cdisc_datetime(warn = FALSE)` silences its
  missing-in-the-middle warning, as `warn = FALSE` silences the warning
  of
  [`parse_iso8601_datetime()`](https://humanpred.github.io/parttime/reference/parse_parttime.md);
  the argument was accepted and ignored.

- An offset with minutes is read after a time that has only an hour:
  `"2015-04-13T10+05:30"` and `"2015-04-13T10.5+05:30"` were `NA`, while
  `"2015-04-13T10+05"` and `"2015-04-13T10:30+05:30"` were parsed.

- [`parse_cdisc_datetime()`](https://humanpred.github.io/parttime/reference/parse_parttime.md)
  does not parse an offset written after a time that is unknown
  throughout, such as `"2003-12-15T-Z"`.

- Seconds written with more digits than a number holds no longer round
  up to 60: `"2015-04-13T10:30:59.99999999999999999"` is a nanosecond
  below 60 seconds, in both parsers.

- A comparison recycles a side of length one, so
  `as.parttime(c("2019", "2021")) < as.parttime("2020")` answers for
  each element where it stopped with “non-conformable arrays”. Lengths
  that do not recycle are an error that gives the two lengths. The
  ordering of two timespans recycles the same way.

- A partial time compares with a `Date`, a `POSIXct` or `POSIXlt` and a
  character vector on either side, which is read with
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  first: a `Date` as a day with no time of day, a date-time as the one
  time it is at its own UTC offset. A bare `NA`, which is logical,
  compares as a missing value. Any other type stops with one error that
  names it, where every such comparison stopped with “‘list’ object
  cannot be coerced to type ‘double’” or a similar message. That
  includes a missing number: `x == NA_real_` and `x == NA_integer_` are
  “not defined”, as `x == 1` is. This uses
  [`chooseOpsMethod()`](https://rdrr.io/r/base/chooseOpsMethod.html), so
  the package now needs R 4.3.0.

- An operator that is not defined for a partial time or a timespan stops
  once, with an error that names the operator and the classes of both
  operands: `x - y`, `x + 1`, `-x`, `diff(x)`, and `==` or any
  arithmetic on timespans. These warned “not defined” and then stopped
  with an unrelated error.

- [`includes()`](https://humanpred.github.io/parttime/reference/includes.md)
  reads a character vector, a `Date` and a date-time as a partial time,
  so `includes(x, "2019-03")` answers where it stopped, and it has
  methods for a timespan: `includes(timespan("2019-03", "2019-06"), x)`
  is `TRUE` for the values that lie wholly within the timespan. Both
  arguments are recycled, and a type with no reading as a partial time
  is an error that names it.

- A subset of a comparison, such as `(x < y)[1:2]`, is still a
  comparison, so
  [`possibly()`](https://humanpred.github.io/parttime/reference/possibly.md)
  and
  [`definitely()`](https://humanpred.github.io/parttime/reference/definitely.md)
  apply to it where they stopped with “no applicable method”.

- Assigning into a comparison, as in `cmp[2] <- TRUE` or
  `cmp[[2]] <- TRUE`, is an error. It changed the value underneath and
  not the answers at each resolution, so printing,
  [`as.logical()`](https://rdrr.io/r/base/logical.html),
  [`possibly()`](https://humanpred.github.io/parttime/reference/possibly.md)
  and
  [`definitely()`](https://humanpred.github.io/parttime/reference/definitely.md)
  went on giving the old answer. Convert the comparison with
  [`possibly()`](https://humanpred.github.io/parttime/reference/possibly.md),
  [`definitely()`](https://humanpred.github.io/parttime/reference/definitely.md)
  or [`as.logical()`](https://rdrr.io/r/base/logical.html) first.
  [`ifelse()`](https://rdrr.io/r/base/ifelse.html) assigns into its
  test, so it needs the converted comparison too; it returned an object
  that printed as the comparison.

- [`has_partial()`](https://humanpred.github.io/parttime/reference/has_partial.md)
  takes a component held in a variable, as in
  `comp <- "month"; has_partial(x, comp)`, which stopped because the
  name of the variable was read in place of its value. A bare component
  name such as `has_partial(x, month)` is still that component, and
  `components =` is always evaluated. The bare name is an error when it
  is ambiguous, which is when a variable of that name holds the name of
  another component, as in `month <- "day"` or a function argument or
  loop variable called `month`: write `"month"` for the component or
  `components = month` for the variable.

- `mday(x) <- value` works for a `partial_time`, as `day(x) <- value`
  did; it stopped for want of a method.

- The replacement accessors (`year(x) <- value`, `month(x) <- value` and
  the others) carry a value outside the range of its field into the
  fields above, as lubridate’s do and as `x[, "month"] <- 13` does:
  `month(x) <- 13` is January of the next year, where it stored
  month 13. A carry of any length is right, such as `day(x) <- 70`.
  Assigning `NA` makes the field unknown. A value that is not numeric,
  not finite, of the wrong length, or fractional for a field other than
  the second is an error, as is a time zone name given to
  `tz(x) <- value`, which takes minutes.

- A lubridate period can be added to a `partial_time` and subtracted
  from one: `x + days(1)`, `days(1) + x` and `x - days(1)`, for one
  period or a vector of them. Adding always stopped (“replacement has
  length zero”) and the other two forms had no method. Each field of the
  period goes to the same field of the value; an unknown field stays
  unknown, a sum out of range carries over, and a missing period gives a
  missing value, where it gave the value back unchanged.

- A field out of range is carried over exactly however far it goes,
  wherever the package does it: assignment into a field
  (`x[, "day"] <- 70`), the replacement accessors, period arithmetic and
  [`to_gmt()`](https://humanpred.github.io/parttime/reference/to_gmt.md).
  A day was taken no further than the month beside its own, so
  `x[, "day"] <- 70` on the 2nd of January gave the 8th of March (now
  the 11th) and `x[, "day"] <- 60` gave the 29th of February 2019 (now
  the 1st of March). A value too large to carry exactly, beyond `2^52`
  in size, is an error.

- Carrying over keeps the known fields of a value that has an unknown
  field above them, such as `"2003-12--T13:15:17"` or
  `"2003-12-15T13:-:17"`: the unknown field takes the carry and stays
  unknown, and each known field keeps its own remainder. Such a value
  lost every field below the unknown one, for example its time of day in
  [`to_gmt()`](https://humanpred.github.io/parttime/reference/to_gmt.md).

- The `tz` argument of
  [`impute_time()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  and the functions beside it is read as the option
  `parttime.assume_tz_offset` is. It keeps the minutes of an offset,
  where `"+0530"` imputed +05:00 and `"-0530"` imputed -06:00. A time
  zone name is an error, where it was read as the offset that zone had
  on 1970-01-01, and so is a bare number as text such as `"5"`, where it
  was read as five minutes. Both the argument and the option now also
  take `"Z"`, `"+HH:MM"` and `"+HH"`.

- [`impute_time_min()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  and
  [`impute_time_max()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  give the earliest and the latest time of a value whose UTC offset is
  unknown: the minimum imputes +14:00 and the maximum -12:00, where they
  imputed the reverse and the maximum could come before the minimum.
  They, and
  [`impute_time_mid()`](https://humanpred.github.io/parttime/reference/impute_time.md),
  impute their `tz` for an unknown offset whatever offset
  `parttime.assume_tz_offset` assumes.

- [`to_gmt()`](https://humanpred.github.io/parttime/reference/to_gmt.md)
  returns a value whose UTC offset is unknown as it is, where it removed
  the hour, minute and second and labelled the value +00:00. A missing
  value is returned as it is too, with no offset, where it came back
  labelled +00:00.

- `impute_time(res = )` and the functions beside it stop with an error
  for a resolution that is not a field, such as `"week"`, where they
  imputed every field.

- A `POSIXct` given to
  [`impute_time()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  as the time to impute from keeps its time of day and its UTC offset.
  It was read through
  [`as.character()`](https://rdrr.io/r/base/character.html), which
  writes midnight as a date alone, so only the date was imputed, and the
  offset was lost. A value of a type that
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  does not convert, such as a number, is now an error, where it was read
  as text.

- [`rep()`](https://rdrr.io/r/base/rep.html) of a partial time repeats
  as base R does: `rep(x, 2)` repeats the whole vector, where it
  repeated each element, and `times` takes one count per element.

- [`head()`](https://rdrr.io/r/utils/head.html) and
  [`tail()`](https://rdrr.io/r/utils/head.html) of a partial time work.
  They stopped because [`dim()`](https://rdrr.io/r/base/dim.html) gave
  the length, which made a partial time look like an array to base R.
  [`dim()`](https://rdrr.io/r/base/dim.html) now gives `NULL`, as for
  any other vector, so [`nrow()`](https://rdrr.io/r/base/nrow.html) does
  too; use [`length()`](https://rdrr.io/r/base/length.html).

- `x[] <- value` assigns every element of a partial time, where it
  stopped. `x[i] <- value` reads `i` as `x[i]` does, so an index that is
  missing, is a negative position past the end, or is a logical vector
  of another length is an error. A positive position past the end
  lengthens the vector, as it does for a base R vector, with missing
  values in between, so [`rbind()`](https://rdrr.io/r/base/cbind.html)
  of data frames that hold a partial time column works. Reading or
  assigning a field of an empty vector, `x[, "month"]`, works.

- [`max()`](https://rdrr.io/r/base/Extremes.html) and
  [`min()`](https://rdrr.io/r/base/Extremes.html) of one partial time
  with `na.rm = TRUE` return it, where they stopped. Of no values, or of
  only missing values with `na.rm = TRUE`, they return a missing value
  with a warning, where they stopped; base R gives an infinite `Date` in
  that case, which a partial time cannot hold. Values that agree in
  every field they share no longer stop `na.rm = TRUE`.

- [`sort()`](https://rdrr.io/r/base/sort.html),
  [`order()`](https://rdrr.io/r/base/order.html),
  [`min()`](https://rdrr.io/r/base/Extremes.html),
  [`max()`](https://rdrr.io/r/base/Extremes.html) and
  [`range()`](https://rdrr.io/r/base/range.html) place a partial time by
  the time it denotes, in UTC, where they compared the fields as
  written: `10:00+05:00` now sorts before `08:00Z`, and for values with
  every field known they agree with `<`. A partial value with an offset
  other than zero can still be placed otherwise than `<` finds, because
  only its known fields are converted: one with no time of day, and one
  with its hour known and its minute unknown at an offset that has
  minutes.
  [`vctrs::vec_order()`](https://vctrs.r-lib.org/reference/vec_order.html),
  [`vctrs::vec_sort()`](https://vctrs.r-lib.org/reference/vec_order.html)
  and
  [`dplyr::arrange()`](https://dplyr.tidyverse.org/reference/arrange.html)
  use the same key. A value with an unknown offset is placed as written.
  Values at the same time share a rank, so `order(x, y)` goes on to `y`
  for them. [`range()`](https://rdrr.io/r/base/range.html) has a method
  and returns [`min()`](https://rdrr.io/r/base/Extremes.html) then
  [`max()`](https://rdrr.io/r/base/Extremes.html). See
  [`?xtfrm.partial_time`](https://humanpred.github.io/parttime/reference/xtfrm.partial_time.md).

- [`parttime::pmax()`](https://rdrr.io/r/base/Extremes.html) and
  [`parttime::pmin()`](https://rdrr.io/r/base/Extremes.html) no longer
  exist, so attaching the package no longer masks base R’s for every
  class. [`base::pmax()`](https://rdrr.io/r/base/Extremes.html) and
  [`base::pmin()`](https://rdrr.io/r/base/Extremes.html) work on a
  partial time and are what `pmax(x, y)` now calls: they recycle, treat
  a missing value as for any vector, and follow the UTC offset as `<`
  does. Two things differ from the removed functions. Where `<` cannot
  say which value is the earlier (`"2017"` and `"2017-01"`), the value
  of the first argument is kept, where the less complete one was
  returned; and `na.rm = TRUE` concerns wholly missing values only,
  where it also made the more complete value win. Give them partial
  times: convert other arguments with
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  first. The first argument must be a partial time, since
  `pmax("2020", x)` returns a list without a warning, as it did before.
  See “Elementwise extremes” in
  [`?max.partial_time`](https://humanpred.github.io/parttime/reference/max.partial_time.md).

- The help for [`max()`](https://rdrr.io/r/base/Extremes.html) and
  [`min()`](https://rdrr.io/r/base/Extremes.html) says what they return
  for partial values (an unknown field is a missing value, so without
  `na.rm` the value that says least wins among those level so far), and
  its example runs.

- A partial time combines with a `Date` or a `POSIXct` into a partial
  time, where `c(x, as.Date("2020-01-01"))` stopped. The other values
  are converted as
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  converts them. This holds for [`c()`](https://rdrr.io/r/base/c.html)
  when its first argument is a partial time, and in any order for
  [`vctrs::vec_c()`](https://vctrs.r-lib.org/reference/vec_c.html),
  [`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html),
  [`dplyr::if_else()`](https://dplyr.tidyverse.org/reference/if_else.html),
  [`dplyr::coalesce()`](https://dplyr.tidyverse.org/reference/coalesce.html)
  and joins. See
  [`?vec_ptype2.partial_time`](https://humanpred.github.io/parttime/reference/vec_ptype2.partial_time.md).

- `c(x, "2020")` works when `x` is a partial time, where it stopped:
  [`c()`](https://rdrr.io/r/base/c.html) converts text with
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md),
  which warns of text it cannot parse and gives a missing value for it.
  Text has no common type with a partial time, so
  [`vctrs::vec_c()`](https://vctrs.r-lib.org/reference/vec_c.html),
  [`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html),
  [`dplyr::if_else()`](https://dplyr.tidyverse.org/reference/if_else.html),
  [`dplyr::coalesce()`](https://dplyr.tidyverse.org/reference/coalesce.html)
  and joins still refuse the combination, as before: otherwise a text
  column would be read as dates, and a join would match text that does
  not parse to a missing key. Convert text with
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  first.

- parttime requires vctrs 0.4.0 or later, where it asked for 0.2.0.
  Assignment with `x[i] <- value` needs
  `vctrs::vec_as_location(missing = "error")` to refuse every form of
  `NA` index, and ordering needs
  [`vctrs::vec_order()`](https://vctrs.r-lib.org/reference/vec_order.html)
  to use the comparison proxy of the class.

- [`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html),
  [`as.POSIXlt()`](https://rdrr.io/r/base/as.POSIXlt.html),
  [`as.Date()`](https://rdrr.io/r/base/as.Date.html),
  [`as.double()`](https://rdrr.io/r/base/double.html) and
  [`as.numeric()`](https://rdrr.io/r/base/numeric.html) warn when a
  value is partial, as they were written to: the warning never fired. It
  names the missing fields and says what the conversion does with them
  (a missing time of day is read as zero; a value with no year, month,
  day or UTC offset converts to `NA`). `warn = FALSE` turns it off. A
  value with no year now converts to `NA`, where it gave a date in
  year 0. The conversions are documented in
  [`?partial_time_conversion`](https://humanpred.github.io/parttime/reference/partial_time_conversion.md).

- [`as.character()`](https://rdrr.io/r/base/character.html), and so
  [`paste()`](https://rdrr.io/r/base/paste.html) and
  [`write.csv()`](https://rdrr.io/r/utils/write.table.html), write ISO
  8601 text that
  [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  reads back as the same value: `"2019"`, `"2019-03-04T10:30:15.25"`,
  `"2019-03-04T10:30+05:30"`. It wrote `"2019 +0000"`, which did not
  parse. Seconds keep the whole of their fraction, the UTC offset is
  written as `+hh:mm` only when it is not the assumed one (as
  [`format()`](https://rdrr.io/r/base/format.html) decides), a field
  unknown before a known one is written in the CDISC form
  (`"2003---15"`, where the month was dropped), and a fractional hour or
  minute is a clear error. See
  [`?as.character.partial_time`](https://humanpred.github.io/parttime/reference/as.character.partial_time.md)
  for the values that are written but not read back.
  [`format()`](https://rdrr.io/r/base/format.html) and
  [`print()`](https://rdrr.io/r/base/print.html) share the rule for the
  offset, which now compares an offset with the assumed one in whole
  minutes, so they hide an offset within half a minute of the assumed
  one.

- `data.frame(t = x)` and `as.data.frame(x)` hold a `partial_time`
  vector in one column, as a tibble does, where they made seven numeric
  columns (`t.year`, `t.month`, …).
  [`cbind()`](https://rdrr.io/r/base/cbind.html) and
  [`merge()`](https://rdrr.io/r/base/merge.html) of data frames,
  `df$t <- x`, [`write.csv()`](https://rdrr.io/r/utils/write.table.html)
  and printing the data frame work with the column.
  [`summary()`](https://rdrr.io/r/base/summary.html) of a `partial_time`
  vector is new and gives four exact counts (`Length`, `Complete`,
  `Partial`, `NA's`), which
  [`summary()`](https://rdrr.io/r/base/summary.html) of the data frame
  shows for the column. Three base functions do not see the column as
  they saw the seven numeric ones: `na.omit(df)` keeps a row whose
  partial time is missing, without a warning (use `df[!is.na(df$t), ]`),
  and `complete.cases(df)` and `as.matrix(df)` stop (use `!is.na(df$t)`,
  and `df$t <- as.character(df$t)` before
  [`as.matrix()`](https://rdrr.io/r/base/matrix.html)). See “In a data
  frame” in
  [`?parttime`](https://humanpred.github.io/parttime/reference/parttime.md).

- [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  of a matrix finds the seven field columns by name, so their order does
  not matter: a matrix with `month` before `year` was read with the two
  exchanged. A matrix that is not numeric, lacks a field, names one
  twice or has another column is an error that says which. A logical
  matrix that holds only `NA` is still taken as missing values.

- A value that names no real date-time is refused however it is made,
  where only the two text parsers refused it: `parttime(2019, 13)`,
  `parttime(2019, 2, 30)`, a matrix and text read with a custom `format`
  gave values that later stopped
  [`format()`](https://rdrr.io/r/base/format.html). Such a value is made
  `NA` and reported through `on.na`, which is a warning by default, as
  the parsers do. Refused are a month, day, hour, minute or second
  outside its range, a day past the end of its month, a UTC offset
  outside -12:00 to +14:00 that is not the assumed one, a fraction in
  any field but the seconds, and an infinite field. The offset of a
  `POSIXct` or `POSIXlt` is the one the time zone database gives and is
  kept whatever it is: the local mean time of `Asia/Manila` in 1800 is
  15:56 behind UTC.
  [`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html) and the other
  conversions give the instant of such a value, where an offset more
  than 14 hours from UTC gave `NA`. Assigning to a field
  (`x[, "month"] <- 13`) still carries over into the next field. The
  warning or error for a refused value, and the one for text that did
  not parse, no longer name the internal call the value passed through.

## parttime 0.1.2

CRAN release: 2024-01-24

- Minor updates to documentation to handle new `R CMD check` `NOTE`s.

## parttime 0.1.1

CRAN release: 2023-03-08

- Update formals for `vctrs` generic methods to reflect changes in the
  `vctrs` package.

## parttime 0.1.0

CRAN release: 2022-11-04

- Reworked `pmax` and `pmin` handling to address edge case failure
  modes. Performance may be impacted. If you identify performance
  regressions that impact your work, please file a ticket.
  ([\#35](https://github.com/humanpred/parttime/issues/35),
  [@dgkf](https://github.com/dgkf))

- Renamed `parse_iso8601` to `parse_iso8601_datetime` to prepare for
  introduction of an alternative parser for iso8601 timespans.
  ([\#38](https://github.com/humanpred/parttime/issues/38),
  [@dgkf](https://github.com/dgkf))

- New format added for CDISC-style datetime strings. Can be used via
  `as.parttime(..., format = parse_cdisc_datetime)`.
  ([\#38](https://github.com/humanpred/parttime/issues/38),
  [@dgkf](https://github.com/dgkf))

- `as.parttime` will now, by default, show warnings when some strings
  fail to parse into the provided format. Behavior can be configured
  using the new `on.na` parameter.
  ([\#36](https://github.com/humanpred/parttime/issues/36),
  [@dgkf](https://github.com/dgkf))

- extends `lubridate`-style accessor and assignment helpers, such as
  [`year()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  and `year()<-`. Unfortuntely, many are provided as S4 generics, and
  may be masked by other packages that extend these generics. Some
  generic-like functions are provided only as non-generic forms in
  `lubridate` and will always be masked, such as
  [`tz()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md).
  ([\#14](https://github.com/humanpred/parttime/issues/14),
  [@dgkf](https://github.com/dgkf)).

- added `format` parameter to `as.parttime`, allowing for custom regular
  expressions or functions to be used to parse non-iso formats. If other
  established standards are regularly needeed, they could be included
  with the package.
  ([\#13](https://github.com/humanpred/parttime/issues/13),
  [@dgkf](https://github.com/dgkf))

- added `res` (“resolution”) parameter to the `impute_*` family of
  functions, allowing for only some field up until the provided
  resolution to be imputed. With this, also added `impute_date_*`
  alternatives which default to imputing to a `"day"` resolution.
  ([\#12](https://github.com/humanpred/parttime/issues/12),
  [@dgkf](https://github.com/dgkf))

- rename `is_partial_*` to `has_partial_*` to avoid ambiguity with class
  checks

- removed some deprecated `pillar` interfaces

- bring package up-to-speed with `vctrs` package changes from last few
  years

- fixed subset assignment operators \[\<- and \[\[\<-

- improved imputation as to not introduce dates that aren’t viable for
  the given month

## parttime 0.0.1

- initial release including loose parsing of ISO 8601 datetime formats
  using parsedate

- tibble column formatting using pillar

- coersion to and from POSIX, Date and character
