# Format individual components of a parttime matrix

Format individual components of a parttime matrix

## Usage

``` r
format_field_matrix(
  x,
  verbose = getOption("parttime.print_verbose", FALSE),
  tz,
  ...
)
```

## Arguments

- x:

  a parttime `matrix` to format

- verbose:

  a `logical` value indicating whether to include full timestamps, even
  if partially missing.

- tz:

  a `logical` value indicating whether to include timezone information.
  By default, will only display time zones if they are not missing and
  not equal to the assumed timezone option. The two are compared in
  whole minutes, so an offset within half a minute of the assumed one is
  not displayed.

- ...:

  Ignored: the arguments
  [`format.data.frame()`](https://rdrr.io/r/base/format.html) passes to
  every column, such as `digits` and `justify`.
