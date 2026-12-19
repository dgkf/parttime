# Find unique forms of inputs

Find unique forms of inputs

## Usage

``` r
sample_date_string_styles(x)
```

## Arguments

- x:

  A `character` vector of datetime strings

## Value

The indices of the first instance of unique datatime formats

## Examples

``` r
x <- c("2022", "T02:01", "2023", "Y1970", "2021-01", "2024-12")
x[parttime:::sample_date_string_styles(x)]
#> [1] "2022"    "T02:01"  "Y1970"   "2021-01"
```
