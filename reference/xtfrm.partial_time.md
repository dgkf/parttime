# Put partial_times in order

[`base::sort()`](https://rdrr.io/r/base/sort.html) and
[`base::order()`](https://rdrr.io/r/base/order.html) reach a classed
vector through [`base::xtfrm()`](https://rdrr.io/r/base/xtfrm.html);
[`vctrs::vec_order()`](https://vctrs.r-lib.org/reference/vec_order.html),
[`vctrs::vec_sort()`](https://vctrs.r-lib.org/reference/vec_order.html)
and
[`dplyr::arrange()`](https://dplyr.tidyverse.org/reference/arrange.html)
reach it through
[`vctrs::vec_proxy_compare()`](https://vctrs.r-lib.org/reference/vec_proxy_compare.html).
The two methods here use one key, so base R and vctrs put a
`partial_time` in the same order.
[`min()`](https://rdrr.io/r/base/Extremes.html),
[`max()`](https://rdrr.io/r/base/Extremes.html) and
[`range()`](https://rdrr.io/r/base/range.html) use the same key.

## Usage

``` r
# S3 method for class 'partial_time'
xtfrm(x)

# S3 method for class 'partial_time'
vec_proxy_compare(x, ...)
```

## Arguments

- x:

  a partial_time object

- ...:

  unused

## Value

For [`xtfrm()`](https://rdrr.io/r/base/xtfrm.html), an integer vector of
ranks. For `vec_proxy_compare()`, a data frame of the year, month, day,
hour, minute and second in UTC, one row per element.

## Details

The key is the date and time of each value as it reads in UTC, compared
field by field from the year down.

- A value recorded with a UTC offset is converted with
  [`to_gmt()`](https://humanpred.github.io/parttime/reference/to_gmt.md),
  so `10:00+05:00`, which is 05:00 in UTC, comes before `08:00Z`. `<`
  makes the same conversion, so for values with every field known the
  order agrees with `<`. Only the key is converted: the values keep the
  offset they were written with.

- A value whose offset is unknown cannot be converted. That arises when
  the option `parttime.assume_tz_offset` was `NA` as the value was made;
  see
  [parttime_options](https://humanpred.github.io/parttime/reference/parttime_options.md).
  Such a value is placed by its date and time as written, which is where
  it would be if it were in UTC.

- An unknown field comes after every known value of that field, so of
  values that agree as far as they go, the one that says more comes
  first: `"2015-04-13"`, then `"2015-04"`, then `"2015"`.

Values with the same key share a rank, so `order(x, y)` goes on to `y`
for them. A wholly missing value ranks `NA`, so
[`sort()`](https://rdrr.io/r/base/sort.html) drops it as it does for any
other vector, and [`order()`](https://rdrr.io/r/base/order.html) puts it
last.

## Partial values with an offset

The order agrees with `<` for values with every field known. For a
partial value with an offset other than zero it need not: only the
fields that are known are converted, so the key can place such a value
on the other side of a value that `<` finds it definitely before or
after. There are two cases.

- A value with no time of day is placed by its date as written, because
  an offset has no hour to move. The first of January 2020 at `+05:00`
  ends at 19:00 in UTC on that day, so `<` finds it before
  `2020-01-01T20:00Z`. Its key has the same date and an unknown hour,
  which comes last, so it is sorted after.

- A value with its hour known and its minute unknown, at an offset that
  has minutes, has the hours of the offset subtracted and not the
  minutes. Ten o'clock at `+05:30` lies between 04:30 and 05:30 in UTC,
  so `<` finds it before `05:45Z` on that day. Its key has hour 5 and an
  unknown minute, so it is sorted after.

Neither arises for a value at offset zero, which needs no conversion.

## Examples

``` r
x <- as.parttime(c("2015-04-13", "2015", "2015-04", "2014-12-31"))
order(x)
#> [1] 4 1 3 2
format(sort(x))
#> [1] "\"2014\033[38;5;246m-\033[39m12\033[38;5;246m-\033[39m31\""                      
#> [2] "\"2015\033[38;5;246m-\033[39m\033[38;5;246m0\033[39m4\033[38;5;246m-\033[39m13\""
#> [3] "\"2015\033[38;5;246m-\033[39m\033[38;5;246m0\033[39m4\""                         
#> [4] "\"2015\""                                                                        

# 10:00+05:00 is 05:00 in UTC, so it is the earlier of the two
y <- as.parttime(c("2020-01-01T08:00Z", "2020-01-01T10:00+05:00"))
order(y)
#> [1] 2 1
y[2] < y[1]
#> [1] TRUE
```
