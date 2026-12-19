# Package index

## Class Constructors

- [`parttime()`](parttime.md) : Create a parttime object
- [`timespan()`](timespan.md) : Create a partial timespan object
- [`as.parttime()`](as.parttime.md) : Coerce an object to a parttime
  object
- [`as.timespan()`](as.timespan.md) : Cast an object to a timespan

## Class Helpers

- [`has_partial()`](has_partial.md) : Test whether a partial_time object
  is incomplete
- [`has_partial_date()`](has_partial_date.md) : Test whether a
  partial_time object's date components are incomplete
- [`has_partial_time()`](has_partial_time.md) : Test whether a
  partial_time object's time components are incomplete
- [`is_partial_time()`](is_parttime.md)
  [`is.partial_time()`](is_parttime.md)
  [`is_parttime()`](is_parttime.md) [`is.parttime()`](is_parttime.md) :
  Shorthand for checking partial time inheritance
- [`is_timespan()`](is_timespan.md) : Shorthand for checking timespan
  inheritance

## Generics

### base generics

- [`c(`*`<partial_time>`*`)`](c.partial_time.md) : Concatenate
  partial_time objects
- [`is.na(`*`<partial_time>`*`)`](is.na.partial_time.md) : Check if
  elements of a partial time vector is NA
- [`is.na(`*`<timespan>`*`)`](is.na.timespan.md) : Check if elements of
  a partial time vector is NA
- [`max(`*`<partial_time>`*`)`](max.partial_time.md) : Get the maximum
  of a parttime vector
- [`min(`*`<partial_time>`*`)`](min.partial_time.md) : Get the minimum
  of aparttime vector
- [`pmax()`](pmax.md) : Maxima and Minima
- [`pmax(`*`<partial_time>`*`)`](pmax.partial_time.md) : Get the
  elementwise maximum of parttime vectors
- [`pmin()`](pmin.md) : Maxima and Minima
- [`pmin(`*`<partial_time>`*`)`](pmin.partial_time.md) : Get the
  elementwise minimum of parttime vectors
- [`dim(`*`<partial_time>`*`)`](dim.partial_time.md) : parttime vector
  dimensions
- [`format(`*`<partial_time>`*`)`](format.partial_time.md) : Format a
  parttime object
- [`format(`*`<pillar_shaft_partial_time>`*`)`](format.pillar_shaft_partial_time.md)
  : parttime pillar formatting
- [`xtfrm(`*`<partial_time>`*`)`](xtfrm.partial_time.md) : Rank a
  partial_time for base sorting and ordering

### stats-style timeseries accessors

- [`start()`](start.md) : start S3 generic
- [`end()`](end.md) : end S3 generic

### lubridate-style accessors & assignment

`lubridate` interoperability with available generics (such as `year` and
`year<-`)

- [`year()`](parttime_access_and_assign.md)
  [`` `year<-`() ``](parttime_access_and_assign.md)
  [`month()`](parttime_access_and_assign.md)
  [`` `month<-`() ``](parttime_access_and_assign.md)
  [`mday()`](parttime_access_and_assign.md)
  [`` `mday<-`() ``](parttime_access_and_assign.md)
  [`day()`](parttime_access_and_assign.md)
  [`` `day<-`() ``](parttime_access_and_assign.md)
  [`hour()`](parttime_access_and_assign.md)
  [`` `hour<-`() ``](parttime_access_and_assign.md)
  [`minute()`](parttime_access_and_assign.md)
  [`` `minute<-`() ``](parttime_access_and_assign.md)
  [`second()`](parttime_access_and_assign.md)
  [`` `second<-`() ``](parttime_access_and_assign.md)
  [`tz()`](parttime_access_and_assign.md)
  [`` `tz<-`() ``](parttime_access_and_assign.md) : Datetime component
  access and assignment functions
- [`as.interval(`*`<partial_time>`*`)`](as.interval-partial_time-method.md)
  : Wrapper for lubridate as.interval
- [`as.interval(`*`<timespan>`*`)`](as.interval-timespan-method.md) :
  Wrapper for lubridate as.interval
- [`is.timespan()`](is.timespan.md) : Shorthand for checking timespan
  inheritance

### pillar methods

- [`format(`*`<pillar_shaft_partial_time>`*`)`](format.pillar_shaft_partial_time.md)
  : parttime pillar formatting
- [`pillar_shaft(`*`<partial_time>`*`)`](pillar_shaft.partial_time.md) :
  parttime as pillar shaft
- [`obj_print_data(`*`<partial_time>`*`)`](obj_print_data.partial_time.md)
  : parttime data output
- [`obj_print_footer(`*`<partial_time>`*`)`](obj_print_footer.partial_time.md)
  : parttime footer
- [`obj_print_header(`*`<partial_time>`*`)`](obj_print_header.partial_time.md)
  : parttime output header
- [`type_sum(`*`<partial_time>`*`)`](type_sum.partial_time.md) :
  parttime type name

## Operators

- [`Ops(`*`<partial_time>`*`)`](Ops.partial_time.md) : Handler for Ops
  generics for partial_time objects
- [`Ops(`*`<timespan>`*`)`](Ops.timespan.md) : Handler for Ops generics
  for timespan objects
- [`` `+`( ``*`<partial_time>`*`,`*`<Period>`*`)`](plus-partial_time-Period-method.md)
  : Addition of a lubridate Period to a parttime partial_time
- [`definitely()`](definitely.md) : "Definitely" generic for resolving
  uncertainty
- [`definitely(`*`<partial_time_logical>`*`)`](definitely.partial_time_logical.md)
  : Determine whether a partial_time logical matrix is definitely TRUE
- [`possibly()`](possibly.md) : "Possibly" generic for resolving
  uncertainty
- [`possibly(`*`<partial_time_logical>`*`)`](possibly.partial_time_logical.md)
  : Determine whether a partial_time logical matrix is possibly TRUE

## Imputation

- [`impute_time()`](impute_time.md) [`impute_date()`](impute_time.md)
  [`impute_time_min()`](impute_time.md)
  [`impute_date_min()`](impute_time.md)
  [`impute_time_max()`](impute_time.md)
  [`impute_date_max()`](impute_time.md)
  [`impute_time_mid()`](impute_time.md)
  [`impute_date_mid()`](impute_time.md) : Impute a partial time object
  with a timestamp or specific fields

## Utilities

- [`includes()`](includes.md) : Determine whether one object includes
  another
- [`includes(`*`<partial_time>`*`)`](includes.partial_time.md) :
  Determine whether a partial time contains an object
- [`includes.partial_time(`*`<partial_time>`*`)`](includes.partial_time.partial_time.md)
  : Test for whether a timestamp could be included within parttime
  uncertainty
- [`normalize_month_day()`](normalize_month_day.md) : Normalize days in
  month back to day limit for a given month
- [`propagate_na()`](propagate_na.md) : Propegate field missingness from
  higher to lower resolution
- [`reflow_fields()`](reflow_fields.md) : Reflow potentially invalid
  time components to adjacent fields
- [`to_gmt()`](to_gmt.md) : Generic for coercing timestamps to GMT
  timezone
- [`trim()`](trim.md) : Shorten a timespan

## Indexing and indexed assignment

Base-R-style vector indexing and assignment as a vector, or accessors to
the underlying matrix.

- [`` `[`( ``*`<partial_time>`*`)`](parttime_extract.md)
  [`` `[[`( ``*`<partial_time>`*`)`](parttime_extract.md)
  [`` `[<-`( ``*`<partial_time>`*`)`](parttime_extract.md)
  [`` `[[<-`( ``*`<partial_time>`*`)`](parttime_extract.md) : Indexing
  operators for partial_time objects

## vctrs interoperability

- [`vec_cast(`*`<logical.partial_time>`*`)`](vec_cast.logical.partial_time.md)
  : Cast partial time to logical
- [`vec_cast(`*`<partial_time.Date>`*`)`](vec_cast.partial_time.Date.md)
  : Cast a Date to a partial time
- [`vec_cast(`*`<partial_time.POSIXt>`*`)`](vec_cast.partial_time.POSIXt.md)
  : Cast a date-time to a partial time
- [`vec_cast(`*`<partial_time>`*`)`](vec_cast.partial_time.md) : Cast to
  partial time object
- [`vec_cast(`*`<partial_time.character>`*`)`](vec_cast.partial_time.character.md)
  : Coerce character date representations to parttime objects
- [`vec_cast(`*`<partial_time.default>`*`)`](vec_cast.partial_time.default.md)
  : Default handler for casting to a partial time
- [`vec_cast(`*`<partial_time.matrix>`*`)`](vec_cast.partial_time.matrix.md)
  : Cast a matrix to a partial time
- [`vec_cast(`*`<timespan>`*`)`](vec_cast.timespan.md) : Cast to
  timespan object
- [`vec_cast(`*`<timespan.character>`*`)`](vec_cast.timespan.character.md)
  : Cast partial time to timespan, representing uncertainty as a range
- [`vec_cast(`*`<timespan.default>`*`)`](vec_cast.timespan.default.md) :
  Default handler for casting to a timespan
- [`vec_cast(`*`<timespan.double>`*`)`](vec_cast.timespan.double.md) :
  Cast an array to a timespan
- [`vec_cast(`*`<timespan.numeric>`*`)`](vec_cast.timespan.numeric.md) :
  Cast an array to a timespan
- [`vec_cast(`*`<timespan.partial_time>`*`)`](vec_cast.timespan.partial_time.md)
  : Cast partial time to timespan, representing uncertainty as a range
- [`vec_ptype_abbr(`*`<partial_time>`*`)`](vec_ptype_abbr.partial_time.md)
  : Abbreviated partial time class name
- [`vec_ptype_full(`*`<partial_time>`*`)`](vec_ptype_full.partial_time.md)
  : Full parttime class name
