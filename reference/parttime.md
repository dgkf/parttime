# Create a parttime object

Create a parttime object

## Usage

``` r
parttime(
  year = NA,
  month = NA,
  day = NA,
  hour = NA,
  min = NA,
  sec = NA,
  tzhour = assumed_tz_offset()/60
)
```

## Arguments

- year:

  numeric vector to use for partial time year component

- month:

  numeric vector to use for partial time month component

- day:

  numeric vector to use for partial time day component

- hour:

  numeric vector to use for partial time hour component

- min:

  numeric vector to use for partial time min component

- sec:

  numeric vector to use for partial time sec component

- tzhour:

  numeric vector to use for partial time tzhour component, the UTC
  offset in hours. The default is the assumed offset, which is UTC
  unless the option `parttime.assume_tz_offset` says otherwise; see
  [parttime_options](https://humanpred.github.io/parttime/reference/parttime_options.md).

## Value

A `partial_time` object. See Details section for further information.

## Details

A `parttime` object (short for its class name, `partial_time`), is a
vector representation of a numeric matrix containing rows for each
vector element and a column for each datetime field.

To inspect the internal representation of a `partial_time` class vector,
you can use `vctrs::field(<pttm>, "pttm_mat")`.

A value that names no real date-time is made `NA`, with a warning that
says why, as
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
does for text that names none. That is a value with:

- a month outside 1 to 12, a day outside 1 to 31, an hour outside 0 to
  23, a minute outside 0 to 59, or seconds outside 0 to under 60;

- a day past the end of its month, such as 30 February, or 29 February
  in a year that is not a leap year. An unknown month allows 31 days,
  and February of an unknown year allows 29;

- a year, month, day, hour or minute that is not a whole number. Only
  the seconds hold a fraction;

- a UTC offset outside -12:00 to +14:00, unless it is the assumed
  offset;

- a field that is infinite or `NaN`.

The same check is made when a partial time is created by `parttime()`,
or by
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
from text in any `format`, from a matrix or from a `Date`. A `POSIXct`
or `POSIXlt` is checked in the same way but for its offset, which is the
one the time zone database gives for that date-time and is kept whatever
it is. Assigning to a field of an existing vector is not checked in this
way: `x[, "month"] <- 13` carries over into the next year.

## In a data frame

A `partial_time` vector is one column of a data frame, as it is of a
tibble. [`data.frame()`](https://rdrr.io/r/base/data.frame.html),
[`cbind()`](https://rdrr.io/r/base/cbind.html) and
[`merge()`](https://rdrr.io/r/base/merge.html) of data frames,
`df$t <- x`, taking rows, printing,
[summary()](https://humanpred.github.io/parttime/reference/summary.partial_time.md)
and [`write.csv()`](https://rdrr.io/r/utils/write.table.html) work with
the column; [`write.csv()`](https://rdrr.io/r/utils/write.table.html)
writes the text of
[as.character()](https://humanpred.github.io/parttime/reference/as.character.partial_time.md).

Three base functions do not ask a column for its missing values or its
text unless it is a plain vector, and a `partial_time` is a record. They
do not see the column as they would see a `Date`:

- `na.omit(df)` keeps a row whose partial time is missing, without a
  warning. Use `df[!is.na(df$t), ]`.

- `complete.cases(df)` stops with an error. Use `!is.na(df$t)`, with
  [`complete.cases()`](https://rdrr.io/r/stats/complete.cases.html) of
  the other columns where they matter.

- `as.matrix(df)` stops with an error. Turn the column into text first:
  `df$t <- as.character(df$t)`.

## Examples

``` r
parttime(2019)
#> <partial_time<YMDhms+tz>[1]> 
#> [1] "2019" 
parttime(2019, 3, 4, 10, 30, 15.5, tzhour = 5.5)
#> <partial_time<YMDhms+tz>[1]> 
#> [1] "2019-03-04 10:30:15.500+05:30" 

# one value for each element; `NA` is a field that is not known
parttime(year = c(2019, 2020), month = c(3, NA))
#> <partial_time<YMDhms+tz>[2]> 
#> [1] "2019-03" "2020"    
```
