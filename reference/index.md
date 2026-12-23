# Package index

## Class Constructors

- [`parttime()`](https://humanpred.github.io/parttime/reference/parttime.md)
  : Create a parttime object
- [`timespan()`](https://humanpred.github.io/parttime/reference/timespan.md)
  : Create a partial timespan object
- [`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
  : Coerce an object to a parttime object
- [`as.timespan()`](https://humanpred.github.io/parttime/reference/as.timespan.md)
  : Cast an object to a timespan

## Options

- [`parttime_options`](https://humanpred.github.io/parttime/reference/parttime_options.md)
  [`parttime.assume_tz_offset`](https://humanpred.github.io/parttime/reference/parttime_options.md)
  [`parttime.print_verbose`](https://humanpred.github.io/parttime/reference/parttime_options.md)
  : Options that parttime reads

## Class Helpers

- [`has_partial()`](https://humanpred.github.io/parttime/reference/has_partial.md)
  : Test whether a partial_time object is incomplete
- [`has_partial_date()`](https://humanpred.github.io/parttime/reference/has_partial_date.md)
  : Test whether a partial_time object's date components are incomplete
- [`has_partial_time()`](https://humanpred.github.io/parttime/reference/has_partial_time.md)
  : Test whether a partial_time object's time components are incomplete
- [`is_partial_time()`](https://humanpred.github.io/parttime/reference/is_parttime.md)
  [`is.partial_time()`](https://humanpred.github.io/parttime/reference/is_parttime.md)
  [`is_parttime()`](https://humanpred.github.io/parttime/reference/is_parttime.md)
  [`is.parttime()`](https://humanpred.github.io/parttime/reference/is_parttime.md)
  : Shorthand for checking partial time inheritance
- [`is_timespan()`](https://humanpred.github.io/parttime/reference/is_timespan.md)
  : Shorthand for checking timespan inheritance

## Generics

### base generics

- [`c(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/c.partial_time.md)
  : Concatenate partial_time objects
- [`is.na(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/is.na.partial_time.md)
  : Check if elements of a partial time vector is NA
- [`is.na(`*`<timespan>`*`)`](https://humanpred.github.io/parttime/reference/is.na.timespan.md)
  : Check if elements of a partial time vector is NA
- [`max(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/max.partial_time.md)
  [`range(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/max.partial_time.md)
  : Get the maximum of a parttime vector
- [`min(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/min.partial_time.md)
  : Get the minimum of a parttime vector
- [`format(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/format.partial_time.md)
  : Format a parttime object
- [`format(`*`<pillar_shaft_partial_time>`*`)`](https://humanpred.github.io/parttime/reference/format.pillar_shaft_partial_time.md)
  : parttime pillar formatting
- [`xtfrm(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/xtfrm.partial_time.md)
  [`vec_proxy_compare(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/xtfrm.partial_time.md)
  : Put partial_times in order
- [`as.character(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/as.character.partial_time.md)
  : Write a partial time as ISO 8601 text
- [`as.POSIXlt(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/partial_time_conversion.md)
  [`as.Date(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/partial_time_conversion.md)
  [`as.double(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/partial_time_conversion.md)
  [`as.POSIXct(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/partial_time_conversion.md)
  : Convert a partial time to a date or a date-time
- [`summary(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/summary.partial_time.md)
  : Summarise a partial time vector

### stats-style timeseries accessors

- [`start()`](https://humanpred.github.io/parttime/reference/start.md) :
  start S3 generic
- [`end()`](https://humanpred.github.io/parttime/reference/end.md) : end
  S3 generic

### lubridate-style accessors & assignment

`lubridate` interoperability with available generics (such as `year` and
`year<-`)

- [`year()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`` `year<-`() ``](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`month()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`` `month<-`() ``](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`mday()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`` `mday<-`() ``](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`day()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`` `day<-`() ``](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`hour()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`` `hour<-`() ``](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`minute()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`` `minute<-`() ``](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`second()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`` `second<-`() ``](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`tz()`](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  [`` `tz<-`() ``](https://humanpred.github.io/parttime/reference/parttime_access_and_assign.md)
  : Datetime component access and assignment functions
- [`as.interval(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/as.interval-partial_time-method.md)
  : Wrapper for lubridate as.interval
- [`as.interval(`*`<timespan>`*`)`](https://humanpred.github.io/parttime/reference/as.interval-timespan-method.md)
  : Wrapper for lubridate as.interval
- [`is.timespan()`](https://humanpred.github.io/parttime/reference/is.timespan.md)
  : Shorthand for checking timespan inheritance

### pillar methods

- [`format(`*`<pillar_shaft_partial_time>`*`)`](https://humanpred.github.io/parttime/reference/format.pillar_shaft_partial_time.md)
  : parttime pillar formatting
- [`pillar_shaft(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/pillar_shaft.partial_time.md)
  : parttime as pillar shaft
- [`obj_print_data(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/obj_print_data.partial_time.md)
  : parttime data output
- [`obj_print_footer(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/obj_print_footer.partial_time.md)
  : parttime footer
- [`obj_print_header(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/obj_print_header.partial_time.md)
  : parttime output header
- [`type_sum(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/type_sum.partial_time.md)
  : parttime type name

## Operators

- [`Ops(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/Ops.partial_time.md)
  : Handler for Ops generics for partial_time objects
- [`Ops(`*`<timespan>`*`)`](https://humanpred.github.io/parttime/reference/Ops.timespan.md)
  : Handler for Ops generics for timespan objects
- [`` `+`( ``*`<partial_time>`*`,`*`<Period>`*`)`](https://humanpred.github.io/parttime/reference/plus-partial_time-Period-method.md)
  [`` `+`( ``*`<Period>`*`,`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/plus-partial_time-Period-method.md)
  [`` `-`( ``*`<partial_time>`*`,`*`<Period>`*`)`](https://humanpred.github.io/parttime/reference/plus-partial_time-Period-method.md)
  : Add a lubridate Period to a partial_time, or subtract one
- [`definitely()`](https://humanpred.github.io/parttime/reference/definitely.md)
  : "Definitely" generic for resolving uncertainty
- [`definitely(`*`<partial_time_logical>`*`)`](https://humanpred.github.io/parttime/reference/definitely.partial_time_logical.md)
  : Determine whether a partial_time logical matrix is definitely TRUE
- [`possibly()`](https://humanpred.github.io/parttime/reference/possibly.md)
  : "Possibly" generic for resolving uncertainty
- [`possibly(`*`<partial_time_logical>`*`)`](https://humanpred.github.io/parttime/reference/possibly.partial_time_logical.md)
  : Determine whether a partial_time logical matrix is possibly TRUE
- [`` `[`( ``*`<partial_time_logical>`*`)`](https://humanpred.github.io/parttime/reference/sub-.partial_time_logical.md)
  [`` `[<-`( ``*`<partial_time_logical>`*`)`](https://humanpred.github.io/parttime/reference/sub-.partial_time_logical.md)
  [`` `[[<-`( ``*`<partial_time_logical>`*`)`](https://humanpred.github.io/parttime/reference/sub-.partial_time_logical.md)
  : Subset a partial time comparison

## Imputation

- [`impute_time()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  [`impute_date()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  [`impute_time_min()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  [`impute_date_min()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  [`impute_time_max()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  [`impute_date_max()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  [`impute_time_mid()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  [`impute_date_mid()`](https://humanpred.github.io/parttime/reference/impute_time.md)
  : Impute a partial time object with a timestamp or specific fields

## Utilities

- [`includes()`](https://humanpred.github.io/parttime/reference/includes.md)
  : Determine whether one object includes another
- [`includes(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/includes.partial_time.md)
  : Determine whether a partial time contains an object
- [`includes.partial_time(`*`<default>`*`)`](https://humanpred.github.io/parttime/reference/includes.partial_time.default.md)
  : Test whether a partial time includes a value that reads as a partial
  time
- [`includes.partial_time(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/includes.partial_time.partial_time.md)
  : Test for whether a timestamp could be included within parttime
  uncertainty
- [`includes(`*`<timespan>`*`)`](https://humanpred.github.io/parttime/reference/includes.timespan.md)
  : Determine whether a timespan contains an object
- [`includes.timespan(`*`<default>`*`)`](https://humanpred.github.io/parttime/reference/includes.timespan.default.md)
  : Test whether a timespan includes a value that reads as a partial
  time
- [`includes.timespan(`*`<timespan>`*`)`](https://humanpred.github.io/parttime/reference/includes.timespan.timespan.md)
  : Test whether one timespan lies within another
- [`normalize_month_day()`](https://humanpred.github.io/parttime/reference/normalize_month_day.md)
  : Normalize days in month back to day limit for a given month
- [`propagate_na()`](https://humanpred.github.io/parttime/reference/propagate_na.md)
  : Propegate field missingness from higher to lower resolution
- [`reflow_fields()`](https://humanpred.github.io/parttime/reference/reflow_fields.md)
  : Reflow potentially invalid time components to adjacent fields
- [`to_gmt()`](https://humanpred.github.io/parttime/reference/to_gmt.md)
  : Generic for coercing timestamps to GMT timezone

## Indexing and indexed assignment

Base-R-style vector indexing and assignment as a vector, or accessors to
the underlying matrix.

- [`` `[`( ``*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/parttime_extract.md)
  [`` `[[`( ``*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/parttime_extract.md)
  [`` `[<-`( ``*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/parttime_extract.md)
  [`` `[[<-`( ``*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/parttime_extract.md)
  : Indexing operators for partial_time objects

## vctrs interoperability

- [`vec_cast(`*`<logical.partial_time>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.logical.partial_time.md)
  : Cast partial time to logical
- [`vec_cast(`*`<partial_time.Date>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.partial_time.Date.md)
  : Cast a Date to a partial time
- [`vec_cast(`*`<partial_time.POSIXt>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.partial_time.POSIXt.md)
  : Cast a date-time to a partial time
- [`vec_cast(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.partial_time.md)
  : Cast to partial time object
- [`vec_cast(`*`<partial_time.character>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.partial_time.character.md)
  : Coerce character date representations to parttime objects
- [`vec_cast(`*`<partial_time.default>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.partial_time.default.md)
  : Default handler for casting to a partial time
- [`vec_cast(`*`<partial_time.matrix>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.partial_time.matrix.md)
  : Cast a matrix to a partial time
- [`vec_cast(`*`<timespan>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.timespan.md)
  : Cast to timespan object
- [`vec_cast(`*`<timespan.character>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.timespan.character.md)
  : Cast partial time to timespan, representing uncertainty as a range
- [`vec_cast(`*`<timespan.default>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.timespan.default.md)
  : Default handler for casting to a timespan
- [`vec_cast(`*`<timespan.double>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.timespan.double.md)
  : Cast an array to a timespan
- [`vec_cast(`*`<timespan.numeric>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.timespan.numeric.md)
  : Cast an array to a timespan
- [`vec_cast(`*`<timespan.partial_time>`*`)`](https://humanpred.github.io/parttime/reference/vec_cast.timespan.partial_time.md)
  : Cast partial time to timespan, representing uncertainty as a range
- [`vec_ptype2(`*`<partial_time.Date>`*`)`](https://humanpred.github.io/parttime/reference/vec_ptype2.partial_time.md)
  [`vec_ptype2(`*`<Date.partial_time>`*`)`](https://humanpred.github.io/parttime/reference/vec_ptype2.partial_time.md)
  [`vec_ptype2(`*`<partial_time.POSIXct>`*`)`](https://humanpred.github.io/parttime/reference/vec_ptype2.partial_time.md)
  [`vec_ptype2(`*`<POSIXct.partial_time>`*`)`](https://humanpred.github.io/parttime/reference/vec_ptype2.partial_time.md)
  : Common type of a partial_time and a date or date-time
- [`vec_ptype_abbr(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/vec_ptype_abbr.partial_time.md)
  : Abbreviated partial time class name
- [`vec_ptype_full(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/vec_ptype_full.partial_time.md)
  : Full parttime class name
- [`xtfrm(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/xtfrm.partial_time.md)
  [`vec_proxy_compare(`*`<partial_time>`*`)`](https://humanpred.github.io/parttime/reference/xtfrm.partial_time.md)
  : Put partial_times in order
