# Wrapper for lubridate as.interval

Wrapper for lubridate as.interval

## Usage

``` r
# S4 method for class 'partial_time'
as.interval(x, start, ...)
```

## Arguments

- x:

  a duration, difftime, period, or numeric object that describes the
  length of the interval

- start:

  a POSIXt or Date object that describes when the interval begins

- ...:

  additional arguments to pass to as.interval

## Value

A `timespan` vector: for each element, the span of time it can denote,
as
[`as.timespan()`](https://humanpred.github.io/parttime/reference/as.timespan.md)
gives
