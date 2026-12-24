# Text a parser read and judged impossible is parttime_impossible_date; text no
# parser read, including a component out of its range, is
# parttime_parse_failure.  Month 13 and hour 25 are not read by the formats,
# so they are parse failures by design.

test_that("out-of-range components are parse failures", {
  withr::local_options(parttime.assume_tz_offset = 0)
  for (text in c("2020-13", "T25:00", "2020-01-01T25:00", "not a date")) {
    expect_warning(x <- as.parttime(text), "^Values could not be parsed", class = "parttime_parse_failure")
    expect_true(is.na(x))
    expect_error(as.parttime(text, on.na = "error"), class = "parttime_parse_failure")
    expect_warning(as.timespan(text), class = "parttime_parse_failure")
  }
  expect_warning(as.parttime("2020-13-01", format = parse_cdisc_datetime), class = "parttime_parse_failure")
})

test_that("values read and judged impossible are impossible dates", {
  withr::local_options(parttime.assume_tz_offset = 0)
  for (text in c("2021-02-29", "2020-02-31", "2015-366", "2019-W53-1", "2015-04-13T10:30+15:00")) {
    expect_warning(x <- as.parttime(text), "^Values that name no real date-time were made NA", class = "parttime_impossible_date")
    expect_true(is.na(x))
    expect_error(as.parttime(text, on.na = "error"), "^Values name no real date-time", class = "parttime_impossible_date")
  }
  expect_warning(as.timespan("2021-02-29"), class = "parttime_impossible_date")
  expect_warning(as.timespan("2019-W53"), class = "parttime_impossible_date")
  expect_warning(as.parttime("2003-12-15T-Z", format = parse_cdisc_datetime), class = "parttime_impossible_date")
  # fields, not text
  expect_warning(parttime(2021, 2, 29), class = "parttime_impossible_date")
})

# A format that parses ISO 8601 and marks the values as `mark` says
mark_with <- function(x, mark, ...) {
  m <- parse_iso8601_datetime(x)
  attr(m, "impossible") <- mark
  m
}

mark_span_with <- function(x, mark, ...) {
  m <- parse_iso8601_datetime_as_timespan(x)
  attr(m, "impossible") <- mark
  m
}

# the first class of each warning `expr` raises, in order
warning_classes <- function(expr) {
  seen <- new.env(parent = emptyenv())
  seen$classes <- character(0)
  withCallingHandlers(expr, warning = function(w) record_class(w, seen))
  seen$classes
}

record_class <- function(w, seen) {
  seen$classes <- c(seen$classes, class(w)[[1L]])
  invokeRestart("muffleWarning")
}

test_that("one value of each kind gives one warning of each class", {
  withr::local_options(parttime.assume_tz_offset = 0)
  w <- testthat::capture_warnings(
    x <- as.parttime(c("2021-02-29", "2020-13", "2020-02-28", NA))
  )
  expect_length(w, 2L)
  expect_identical(
    warning_classes(as.parttime(c("2021-02-29", "2020-13", "2020-02-28", NA))),
    c("parttime_impossible_date", "parttime_parse_failure")
  )
  expect_identical(is.na(x), c(TRUE, TRUE, FALSE, TRUE))
})

test_that("parttime.as_error raises the classes it names as errors", {
  withr::local_options(parttime.assume_tz_offset = 0, parttime.as_error = "parttime_impossible_date")
  expect_error(as.parttime("2021-02-29"), class = "parttime_impossible_date")
  expect_warning(as.parttime("2020-13"), class = "parttime_parse_failure")
  withr::local_options(parttime.as_error = c("parttime_impossible_date", "parttime_parse_failure"))
  expect_error(as.parttime("2020-13"), class = "parttime_parse_failure")
  # a custom on.na function is given the message alone
  expect_message(out <- as.parttime("2020-13", on.na = function(m) message("seen: ", m)), "^seen: Values could not be parsed")
  expect_true(is.na(out))
  expect_silent(as.parttime("2020-13", on.na = "suppress"))
})

test_that("a format function of its own may mark the values it judged impossible", {
  marked <- function(x, ...) {
    m <- parse_iso8601_datetime(x)
    attr(m, "impossible") <- x == "2020-01-01"
    m[attr(m, "impossible"), ] <- NA
    m
  }
  expect_warning(as.parttime("2020-01-01", format = marked), class = "parttime_impossible_date")
})

test_that("an `impossible` attribute of the wrong shape is an error", {
  for (mark in list(c(TRUE, FALSE, TRUE), TRUE, c(NA, FALSE), c("a", "b"))) {
    expect_error(
      as.parttime(c("2020", "2021"), format = mark_with, mark = mark),
      "The attribute `impossible` that `format` gave must be TRUE or FALSE for each of the 2 values",
      class = "parttime_invalid_argument"
    )
  }
  expect_silent(as.parttime(c("2020", "2021"), format = mark_with, mark = c(FALSE, FALSE)))
  expect_error(as.timespan(c("2020", "2021"), format = mark_span_with, mark = TRUE), class = "parttime_invalid_argument")
})
