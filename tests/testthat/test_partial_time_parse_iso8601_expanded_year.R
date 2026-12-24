# ISO 8601 writes a year below 0000 or above 9999 with a sign and five or more
# digits, by agreement between the parties.  It is read only with
# `expanded_years = TRUE`, in the extended form or as a year alone.

expanded <- function(x) {
  unname(as.matrix(as.parttime(x, expanded_years = TRUE, warn = FALSE)))
}

test_that("an expanded year is read when asked, alone or in the extended form", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(
    expanded(c(
      "+12345", "-12345", "+10000", "+123456", "+12345-06", "-12345-06-07",
      "+12345-06-07T10:30:15+05:30", "+12345-123", "+12345-W02-1", "+12345-W02"
    )),
    rbind(
      c(12345, NA, NA, NA, NA, NA, 0),
      c(-12345, NA, NA, NA, NA, NA, 0),
      c(10000, NA, NA, NA, NA, NA, 0),
      c(123456, NA, NA, NA, NA, NA, 0),
      c(12345, 6, NA, NA, NA, NA, 0),
      c(-12345, 6, 7, NA, NA, NA, 0),
      c(12345, 6, 7, 10, 30, 15, 5.5),
      # day 123 of a year that is not a leap year (12345 is not divisible by 4)
      c(12345, 5, 3, NA, NA, NA, 0),
      # 4 January 12345 is a Thursday, so week 1 starts on Monday 1 January
      c(12345, 1, 8, NA, NA, NA, 0),
      c(12345, 1, NA, NA, NA, NA, 0)
    )
  )
  expect_identical(
    unname(parse_iso8601_datetime("+12345", expanded_years = TRUE)[, "year"]),
    12345
  )
})

test_that("an expanded year in the basic form is not read", {
  withr::local_options(parttime.assume_tz_offset = 0)
  for (text in c("+12345-0607", "+12345-06T1030", "-12345-06-07T1030")) {
    expect_warning(
      x <- as.parttime(text, expanded_years = TRUE),
      class = "parttime_parse_failure"
    )
    expect_true(is.na(x))
  }
})

test_that("with the default, an expanded year is a parse failure", {
  for (text in c("+12345", "-12345", "+10000", "-12345-06-07")) {
    expect_warning(x <- as.parttime(text), class = "parttime_parse_failure")
    expect_true(is.na(x))
    expect_error(as.parttime(text, on.na = "error"), class = "parttime_parse_failure")
  }
})

test_that("what the default reads is read the same way with expanded years", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- c(
    "-0004", "+2019", "0004", "2019-03-04", "-00440304", "20190304T1030",
    "-0044-060", "2009-W02-1", "2009-W02"
  )
  expect_identical(
    expanded(x),
    unname(as.matrix(as.parttime(x, warn = FALSE)))
  )
  expect_identical(
    expanded(c("-0004", "+2019", "-00440304"))[, 1:3],
    rbind(c(-4, NA, NA), c(2019, NA, NA), c(-44, 3, 4))
  )
})

test_that("`expanded_years` must be TRUE or FALSE", {
  for (bad in list(NA, "yes", c(TRUE, FALSE), 1)) {
    expect_error(
      as.parttime("2019", expanded_years = bad),
      "`expanded_years` must be TRUE or FALSE",
      class = "parttime_invalid_argument"
    )
  }
})

test_that("a year above 9999 is written with a plus sign", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- parttime(year = c(12345, -12345, 10000, 9999, 0, -1, -9999))
  text <- c("+12345", "-12345", "+10000", "9999", "0000", "-0001", "-9999")
  expect_identical(as.character(x), text)
  expect_identical(format(x, quote = FALSE), text)
  expect_identical(
    as.character(parttime(12345, 6, 7, 10, 30, tzhour = 0)),
    "+12345-06-07T10:30"
  )
  expect_identical(
    crayon::strip_style(format(parttime(12345, 6, 7, tzhour = 0), quote = FALSE)),
    "+12345-06-07"
  )
})

test_that("a year outside 0000 to 9999 is read back with expanded years", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- parttime(
    year = c(12345, -12345, 10000, 2019, -44),
    month = c(6, 1, NA, 3, 2), day = c(7, NA, NA, 4, 29),
    hour = c(10, NA, NA, NA, NA), tzhour = 0
  )
  text <- as.character(x)
  expect_identical(text, c("+12345-06-07T10", "-12345-01", "+10000", "2019-03-04", "-0044-02-29"))
  expect_identical(fields_of(as.parttime(text, expanded_years = TRUE)), fields_of(x))
})

test_that("the timespan of the year 9999 ends in +10000, which is read back", {
  withr::local_options(parttime.assume_tz_offset = 0)
  span <- as.timespan("9999")
  expect_identical(as.character(end(span)), "+10000")
  expect_identical(
    crayon::strip_style(format(span, quote = FALSE)),
    "[9999 — +10000)"
  )
  expect_identical(
    fields_of(as.parttime(as.character(end(span)), expanded_years = TRUE)),
    fields_of(end(span))
  )
})
