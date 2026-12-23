# Summarise a partial time vector

Counts the values of a `partial_time` vector by how much of a date-time
each records. The counts are exact. No earliest or latest value is
given, because partial values do not all have an order.

## Usage

``` r
# S3 method for class 'partial_time'
summary(object, ...)
```

## Arguments

- object:

  A `partial_time` vector.

- ...:

  Not used.

## Value

A named integer vector with four counts:

- `Length`, the number of values;

- `Complete`, the values that record every field, from the year to the
  seconds and the UTC offset;

- `Partial`, the values that record some fields and not others, as
  [`has_partial()`](https://humanpred.github.io/parttime/reference/has_partial.md)
  finds them. A value with a full date and time and no UTC offset is one
  of them;

- `NA's`, the values that record no date and no time, for which
  [`is.na()`](https://rdrr.io/r/base/NA.html) is `TRUE`.

`Complete`, `Partial` and `NA's` add up to `Length`.
[`summary()`](https://rdrr.io/r/base/summary.html) of a data frame shows
the four counts for a `partial_time` column.

## Examples

``` r
x <- as.parttime(c("2019", "2019-03-04T10:30:15", "2019-03-04T10:30:15Z", NA))
summary(x)
#>   Length Complete  Partial     NA's 
#>        4        2        1        1 
summary(data.frame(id = 1:4, t = x))
#>        id              t    
#>  Min.   :1.00   Length  :4  
#>  1st Qu.:1.75   Complete:2  
#>  Median :2.50   Partial :1  
#>  Mean   :2.50   NA's    :1  
#>  3rd Qu.:3.25               
#>  Max.   :4.00               
```
