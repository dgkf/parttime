
# parttime

<!-- badges: start -->

[![CRAN](https://img.shields.io/cran/v/parttime.svg)](https://cran.r-project.org/package=parttime)
![status](https://img.shields.io/static/v1?label=status&message=developing&color=orange)
[![R-CMD-check](https://github.com/humanpred/parttime/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/humanpred/parttime/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/humanpred/parttime/graph/badge.svg)](https://app.codecov.io/gh/humanpred/parttime)
<!-- badges: end -->

A package for a partial datetime class and generics

# Installation

``` r
devtools::install_github("humanpred/parttime")
```

# Quick Start

The `parttime` package aims to make uncertainty in datetimes a central
feature by offering the `partial_time` datetime class.

This includes:

- parsing of a wider range of datetime string formats
- internal representations that captures date component missingness
- overloading of operators for comparison
- mechanisms for resolving datetime uncertainty
- imputation

## Overview

`partial_time`s can be parsed from strings. Any missing data is not
immediately imputed with a known date. Instead, its uncertainty is
preserved as a central part of the `partial_time` class.

``` r
pttms <- as.parttime(c("2026", "2026-02"))
```

We can access the components of each datetime as though the
`partial_time` is a matrix of datetime fields, or using
`lubridate`-style accessors and assignment functions.

``` r
pttms[, "year"]
##    2026 2026-02 
##    2026    2026

pttms[[1, "year"]]
## [1] 2026

year(pttms)  # the first row are names of elements in a named numeric vector
##    2026 2026-02 
##    2026    2026

year(pttms[1])
## [1] 2026

month(pttms[2]) <- 3
pttms
## <partial_time<YMDhmsZ>[2]> 
## [1] "2026"    "2026-03"

month(pttms[1]) <- 3
pttms
## <partial_time<YMDhmsZ>[2]> 
## [1] "2026-03" "2026-03"

month(pttms) <- NA
pttms
## <partial_time<YMDhmsZ>[2]> 
## [1] "2026" "2026"
```

Because `partial_time` objects may have uncertainty, comparison between
times conveys this uncertainty. As a brief example, if we compare our
dates from above we see that it is unclear whether one is greater-than
the other.

``` r
pttms <- as.parttime(c("2026", "2026-02"))
```

``` r
pttms[1] > pttms[2]
## [1] NA

pttms[2] > pttms[1]
## [1] NA
```

This is because `"2026"` could be any date within the calendar year (and
even outside the calendar year if the timezone is unknown!, see
[below](#partial-datetime-comparisons)). In this sense, there are two
other modes of comparison - to determine whether a `partial_time`
*possibly* or *definitely* satisfies a criteria.

``` r
definitely(pttms[1] > pttms[2])
## [1] FALSE

possibly(pttms[2] > pttms[1])
## [1] TRUE
```

As well, a few helper functions are provided to perform imputation. All
imputation functions are wrappers around `impute_time` with varying
defaults for default timestamp and resolution to which imputation is
performed.

``` r
impute_date_max(pttms[2])  # resolve date fields with maximum value
## <partial_time<YMDhmsZ>[1]> 
## [1] "2026-02-28"

impute_time(pttms[1], "1999-06-05T04:03:02")  # arbitrary imputation
## <partial_time<YMDhmsZ>[1]> 
## [1] "2026-06-05 04:03:02"
```

An imputation can be bounded, so that an event recorded as `"2020-11"`
is imputed to no earlier than a first dose on 11 November, and can be
limited to the finer fields, leaving `NA` where a coarser one is
unknown. `coarsest_unknown()` says which field each value is imputed
from, from which the CDISC imputation flags follow.

``` r
events <- as.parttime(c("2020-11", "2020-11-20", "2020"))
impute_date_min(events, not_before = as.Date("2020-11-11"))
## <partial_time<YMDhmsZ>[3]> 
## [1] "2020-11-11" "2020-11-20" "2020-11-11"

impute_date_min(events, up_to = "day")  # impute the day only
## <partial_time<YMDhmsZ>[3]> 
## [1] "2020-11-01" "2020-11-20" NA

coarsest_unknown(events)
## [1] "day"   "hour"  "month"
```

## The `partial_time` class

`partial_time`s are like any other time, but may include `NA`s for some
of their fields. For example, `"1999"` only tells us information about a
year, the month, day, hour, etc. are still unknown. `partial_time`s
should be used for situations when a specific point in time is intended,
but exactly when it occurred is unknown.

## The `timespan` class

Similarly, a `timespan` class is offered, which is meant to represent a
range of times, denoted by a starting and ending `partial_time`.
Timespans might represent a range from the start to the end of a day,
like a `partial_time`, but can also represent ranges where the start and
end are partial times with different resolution.

# Examples

## Parsing Incomplete Timestamps

Parse ISO8601 timestampes using the `parsedate` package’s parser, but
retains information about missingness in the timestamp format.

``` r
iso8601_dates <- c(
  NA,
  "2001",
  "2002-01-01",
  "2004-245", # yearday
  "2005-W13",  # yearweek
  "2006-W02-5",  # yearweek + weekday
  "2007-10-01T08",
  "2008-09-20T08:35",
  "2009-08-12T08:35.048",  # fractional minute
  "2010-07-22T08:35:32",
  "2011-06-13T08:35:32.123",  # fractional second
  "2012-05-23T08:35:32.123Z",  # Zulu time
  "2013-04-14T08:35:32.123+05",  # time offset from GMT
  "2014-03-24T08:35:32.123+05:30",  # time offset with min from GMT
  "20150101T083532.123+0530"  # condensed form
)

as.parttime(iso8601_dates)
## Warning: A partial time cannot hold an ISO 8601 week, so a week date with no
## weekday keeps only what all seven days of the week share. 1 kept the
## year, and the month where the week is inside one ('2005-W13'). To avoid
## loss of datetime resolution, such partial dates are best represented as
## timespans. See `?timespan`.
## <partial_time<YMDhms+tz>[15]> 
##  [1] NA                              "2001"                         
##  [3] "2002-01-01"                    "2004-09-01"                   
##  [5] "2005"                          "2006-01-13"                   
##  [7] "2007-10-01 08"                 "2008-09-20 08:35"             
##  [9] "2009-08-12 08:35:02.880"       "2010-07-22 08:35:32"          
## [11] "2011-06-13 08:35:32.123"       "2012-05-23 08:35:32.123"      
## [13] "2013-04-14 08:35:32.123+05:00" "2014-03-24 08:35:32.123+05:30"
## [15] "2015-01-01 08:35:32.123+05:30"
```

The default parser reads ISO 8601 strictly. Text in another form, such
as a month or a day written with one digit, is read with a regular
expression whose named groups give the fields; a field the pattern does
not name is unknown.

``` r
as.parttime(
  c("2024-7-3", "2022-5"),
  format = "^(?<year>\\d{4})(-(?<month>\\d{1,2})(-(?<day>\\d{1,2}))?)?$"
)
## <partial_time<YMDhmsZ>[2]> 
## [1] "2024-07-03" "2022-05"
```

## Imputing Timestamps

``` r
impute_time("2019", "2000-01-02T03:04:05.006+07:30")
## <partial_time<YMDhmsZ>[1]> 
## [1] "2019-01-02 03:04:05.006"
```

## Partial Datetime Comparisons

Partial timestamps include uncertainty, which means that there is often
uncertainty when comparing between timestamps. To help resolve this
uncertainty there are two helper functions, `possibly` and `definitely`
resolving this uncertainty for when the windows of uncertainty overlap,
or equal (to a given resolution).

``` r
options(parttime.assume_tz_offset = 0)  # assume GMT
parttime(2019) < parttime(2020)
## [1] TRUE

options(parttime.assume_tz_offset = NA)  # don't assume a timezone
parttime(2019) < parttime(2020)
## [1] NA

possibly(parttime(2019) < parttime(2020))
## [1] TRUE

definitely(parttime(2019) < parttime(2020))
## [1] FALSE
```

Given uncertainty in timestamps, we can’t be sure these are equal. In
this situation, `==` will return `NA`.

``` r
parttime(2019) == parttime(2019)
## [1] NA

options(parttime.assume_tz_offset = 0)
definitely(parttime(2019) == parttime(2019), by = "year")
## [1] TRUE

options(parttime.assume_tz_offset = NA)
definitely(parttime(2019) == parttime(2019), by = "year")
## [1] FALSE
```

A comparison with a missing value is not uncertain but missing: it is
`NA`, and `possibly` and `definitely` both leave it `NA`.

``` r
possibly(parttime(NA) < parttime(2019))
## [1] NA

definitely(parttime(NA) < parttime(2019))
## [1] NA
```

## Timespans

Cast a partial time’s missingness to a range of possible values

``` r
as.timespan(parttime(2019))
## <timespan[1]>
## [1] [2019 — 2020)
```

## Tidyverse Compatible `vctrs`

`tibble`-style formatting makes it easy to see which components of each
`partial_time` are missing.

``` r
library(dplyr)
## 
## Attaching package: 'dplyr'
## The following objects are masked from 'package:stats':
## 
##     filter, lag
## The following objects are masked from 'package:base':
## 
##     intersect, setdiff, setequal, union

tibble(dates = iso8601_dates) %>%
  mutate(
    parttimes = as.parttime(dates),
    imputed_times = impute_time_min(parttimes)
  )
## Warning: There was 1 warning in `mutate()`.
## ℹ In argument: `parttimes = as.parttime(dates)`.
## Caused by warning:
## ! A partial time cannot hold an ISO 8601 week, so a week date with no
## weekday keeps only what all seven days of the week share. 1 kept the
## year, and the month where the week is inside one ('2005-W13'). To avoid
## loss of datetime resolution, such partial dates are best represented as
## timespans. See `?timespan`.
## # A tibble: 15 × 3
##    dates             parttimes                     imputed_times                
##    <chr>             <pttm>                        <pttm>                       
##  1 <NA>              NA                            NA                           
##  2 2001              2001                          2001-01-01 00:00:00+14:00    
##  3 2002-01-01        2002-01-01                    2002-01-01 00:00:00+14:00    
##  4 2004-245          2004-09-01                    2004-09-01 00:00:00+14:00    
##  5 2005-W13          2005                          2005-01-01 00:00:00+14:00    
##  6 2006-W02-5        2006-01-13                    2006-01-13 00:00:00+14:00    
##  7 2007-10-01T08     2007-10-01 08                 2007-10-01 08:00:00+14:00    
##  8 2008-09-20T08:35  2008-09-20 08:35              2008-09-20 08:35:00+14:00    
##  9 2009-08-12T08:35… 2009-08-12 08:35:02.880       2009-08-12 08:35:02.880+14:00
## 10 2010-07-22T08:35… 2010-07-22 08:35:32           2010-07-22 08:35:32+14:00    
## 11 2011-06-13T08:35… 2011-06-13 08:35:32.123       2011-06-13 08:35:32.123+14:00
## 12 2012-05-23T08:35… 2012-05-23 08:35:32.123+00:00 2012-05-23 08:35:32.123+00:00
## 13 2013-04-14T08:35… 2013-04-14 08:35:32.123+05:00 2013-04-14 08:35:32.123+05:00
## 14 2014-03-24T08:35… 2014-03-24 08:35:32.123+05:30 2014-03-24 08:35:32.123+05:30
## 15 20150101T083532.… 2015-01-01 08:35:32.123+05:30 2015-01-01 08:35:32.123+05:30
```

# Roadmap

## Summary

The `partial_time` class is pretty complete. The `timespan` and
`partial_difftime` classes are still under construction!

## In-development :construction:

| status | class | function/op | description |
|----|----|----|----|
| :ballot_box_with_check: | `partial_time` | `parttime` | create `partial_time` |
| :ballot_box_with_check: | `partial_time` | `as.parttime` | cast to `partial_time` |
| :ballot_box_with_check: | `partial_time` | `>`,`<`,`<=`,`>=` | comparison operators |
| :ballot_box_with_check: | `partial_time` | `possibly`,`definitely` | uncertainty resolvers |
| :ballot_box_with_check: | `partial_time` | `==`,`!=` | equivalence operators |
| :ballot_box_with_check: | `partial_time` | `min`,`max`,`pmin`,`pmax` | partial time extremes |
| :ballot_box_with_check: | `partial_time` | `impute_time` | imputing partial time |
| :ballot_box_with_check: | `partial_time` | `to_gmt` | convert to gmt timezone |
| :ballot_box_with_check: | `partial_time` | `print` | printing |
| :ballot_box_with_check: | `partial_time` | `format` | format as character |
| :ballot_box_with_check: | `partial_time` | `<vctrs>` | misc `vctrs` functions |
| :ballot_box_with_check: | `partial_time` | `<pillar>` | misc `pillar` functions |
| :black_square_button: | `partial_difftime` | `difftime` | create `partial_difftime` |
| :black_square_button: | `partial_difftime` | `as.difftime` | cast to `partial_difftime` |
| :black_square_button: | `partial_difftime` | `>`,`<`,`<=`,`>=` | comparison operators |
| :black_square_button: | `partial_difftime` | `possibly`,`definitely` | uncertainty resolvers |
| :black_square_button: | `partial_difftime` | `==`,`!=` | equivalence operators |
| :black_square_button: | `partial_difftime` | `min`,`max`,`pmin`,`pmax` | partial difftime extremes |
| :black_square_button: | `partial_difftime` | `print` | printing |
| :black_square_button: | `partial_difftime` | `format` | format as character |
| :black_square_button: | `partial_difftime` | `<vctrs>` | misc `vctrs` functions |
| :black_square_button: | `partial_difftime` | `<pillar>` | misc `pillar` functions |
| :black_square_button: |  | `` `-`(partial_time, partial_difftime) `` | subraction |
| :black_square_button: |  | `` `-`(partial_time, partial_time) `` | subraction |
| :black_square_button: |  | `` `-`(partial_difftime, partial_difftime) `` | subraction |
| :black_square_button: |  | `` `-`(partial_difftime, partial_difftime) `` | addition |
