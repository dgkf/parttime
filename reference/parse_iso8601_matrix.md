# Parse an iso8601 datetime to a parttime-like matrix

Parse an iso8601 datetime to a parttime-like matrix

## Usage

``` r
parse_iso8601_matrix(dates)
```

## Note

In addition to parttime matrix fields, the returned matrix has
additional columns for alternative iso8601 formats such as `yearday`,
`yearweek` and `weakday`.
