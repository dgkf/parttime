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
