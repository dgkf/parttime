# Write a partial time as ISO 8601 text

[`as.character()`](https://rdrr.io/r/base/character.html) writes each
value as ISO 8601 text in the extended form, down to the last field it
records: `"2019"`, `"2019-03"`, `"2019-03-04T10:30:00"`. It is what
[`paste()`](https://rdrr.io/r/base/paste.html) and
[`write.csv()`](https://rdrr.io/r/utils/write.table.html) use. The text
is meant to be read back:
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
gives the value it was written from, when the option
`parttime.assume_tz_offset` is the same at both ends (see
[parttime_options](https://humanpred.github.io/parttime/reference/parttime_options.md)).
For text to show a reader, use
[format()](https://humanpred.github.io/parttime/reference/format.partial_time.md).

## Usage

``` r
# S3 method for class 'partial_time'
as.character(x, ...)
```

## Arguments

- x:

  A `partial_time` vector.

- ...:

  Not used.

## Value

A character vector as long as `x`.

## Details

- Seconds keep their fraction, with as many decimals as the number has.

- The UTC offset is written, as `+05:30` or `-04:00`, only when it is
  known and is not the assumed offset, which is the rule
  [`format()`](https://rdrr.io/r/base/format.html) and
  [`print()`](https://rdrr.io/r/base/print.html) follow. The two are
  compared in whole minutes, so an offset within half a minute of the
  assumed one is left out. Reading the text fills the assumed offset in
  again.

- A field that is unknown before one that is known is written as `-`,
  the form of the CDISC standards: `"2003---15"` is the 15th of an
  unknown month of 2003.
  [`parse_cdisc_datetime()`](https://humanpred.github.io/parttime/reference/parse_parttime.md)
  reads that form and the default parser does not, so such a value is
  read back with `as.parttime(text, format = parse_cdisc_datetime)`.

- A missing value is `NA_character_`.

The text is not read back when no parser has a form for it. It is then
read as `NA`, with the warning
[`as.parttime()`](https://humanpred.github.io/parttime/reference/as.parttime.md)
gives for text it cannot parse, and never as another value. The values
written in such a form are:

- a value with no time of day and an offset to write: the year 2019, the
  month 2019-03 or the date 2019-03-04 at +05:30 when UTC is assumed,
  which are written `"2019+05:30"`, `"2019-03+05:30"` and
  `"2019-03-04+05:30"`. ISO 8601 has an offset only after a time;

- a value with a field unknown before a known one and a negative year,
  `"-0044---15"`. The CDISC parser does not read a signed year;

- a year of more than four digits, such as the year 10000 that ends the
  timespan of the year 9999;

- an offset outside -12:00 to +14:00, which a value cast from a
  `POSIXct` in the local mean time of its zone can hold.

Two kinds of value are read back with another offset than they had:

- a value whose offset is unknown, while an offset is assumed, has no
  offset to write and takes the assumed one when read;

- an offset that is not a whole number of minutes is written to the
  nearest minute.

## Examples

``` r
x <- as.parttime(c("2019", "2019-03-04T10:30:15.25", "2019-03-04T10:30+05:30", NA))
as.character(x)
#> [1] "2019"                   "2019-03-04T10:30:15.25" "2019-03-04T10:30+05:30"
#> [4] NA                      
as.parttime(as.character(x))
#> <partial_time<YMDhms+tz>[4]> 
#> [1] "2019"                    "2019-03-04 10:30:15.250"
#> [3] "2019-03-04 10:30+05:30"  NA                        
```
