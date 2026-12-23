# Generic for coercing timestamps to GMT timezone

Each value is rewritten as the same instant at a UTC offset of zero.

## Usage

``` r
to_gmt(x)
```

## Arguments

- x:

  object to coerce to GMT time

## Value

A time object adjusted to GMT time, in which the values that have an
offset have the offset zero

## Details

A value whose UTC offset is unknown cannot be converted: which time it
is in GMT depends on the offset. It is returned as it is, its offset
still unknown.

## Examples

``` r
to_gmt(as.parttime(c("2015-04-13T23:30:00+02:00", "2015-04-13T02:30:00-05:00")))
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2015-04-13 21:30:00" "2015-04-13 07:30:00" 
```
