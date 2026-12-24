test_that("format.timespan properly indicates entirely abscent timespans", {
  expect_silent(tmspn <- as.timespan("", on.na = "suppress"))
  expect_silent(fmt <- crayon::strip_style(format(tmspn)))
  expect_equal(fmt, "NA")
})

test_that("format.timespan() passes verbose and tz to format_field_matrix()", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  span <- timespan("2019", "2020")

  expect_identical(
    crayon::strip_style(format(span, verbose = TRUE)),
    "[2019-??-?? ??:??:?? \u2014 2020-??-?? ??:??:??)"
  )
  expect_identical(
    crayon::strip_style(format(span, tz = TRUE)),
    "[2019+00:00 \u2014 2020+00:00)"
  )
  expect_identical(
    crayon::strip_style(format(span, verbose = TRUE, tz = TRUE)),
    "[2019-??-?? ??:??:??+00:00 \u2014 2020-??-?? ??:??:??+00:00)"
  )

  with_offset <- timespan("2019-01-01T10:00+05:30", "2019-01-01T12:00+05:30")
  expect_identical(
    crayon::strip_style(format(with_offset, tz = FALSE)),
    "[2019-01-01 10:00 \u2014 2019-01-01 12:00)"
  )
})
