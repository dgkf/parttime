# The seven fields of each value, parsed with no warning of any kind.
silent_fields <- function(x) {
  expect_silent(out <- as.parttime(x))
  unname(as.matrix(out))
}

test_that("a decimal comma is read as a decimal point", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # every place the pattern takes a fraction: of a second and of a minute,
  # with and without separators, alone and before an offset
  cases <- rbind(
    data.frame(text = "2011-06-13T08:35:32,123", min = 35, sec = 32.123, tzhour = 0),
    data.frame(text = "20110613T083532,123", min = 35, sec = 32.123, tzhour = 0),
    data.frame(text = "2011-06-13T08:35:32,5Z", min = 35, sec = 32.5, tzhour = 0),
    data.frame(text = "2011-06-13T08:35:32,25+05:30", min = 35, sec = 32.25, tzhour = 5.5),
    data.frame(text = "20110613T083532,25-0530", min = 35, sec = 32.25, tzhour = -5.5),
    data.frame(text = "2011-06-13T08:35:00,0", min = 35, sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13T08:35,5", min = 35, sec = 30, tzhour = 0),
    data.frame(text = "20110613T0835,5", min = 35, sec = 30, tzhour = 0),
    data.frame(text = "2011-06-13T08:35,25-05:00", min = 35, sec = 15, tzhour = -5),
    data.frame(text = "2011-06-13 08:35,75", min = 35, sec = 45, tzhour = 0)
  )
  expected <- cbind(2011, 6, 13, 8, cases$min, cases$sec, cases$tzhour)
  expect_identical(silent_fields(cases$text), expected)
  # the same values written with a point
  expect_identical(silent_fields(chartr(",", ".", cases$text)), expected)
  # one value, and a comma among values that have none
  expect_identical(silent_fields(cases$text[1]), expected[1, , drop = FALSE])
  expect_identical(
    silent_fields(c("2011-06-13", NA, cases$text[1]))[, 6],
    c(NA, NA, 32.123)
  )
})

test_that("a comma that is not a decimal fraction is not parsed", {
  x <- c(
    "2011-06-13T08:35:32,", "2011-06-13T08:35:32,1,2", "2011-06-13T08:35:32.1,2",
    "2011,06,13", "2011-06-13T08:35:,5"
  )
  expect_identical(
    unname(is.na(suppressWarnings(as.parttime(x)))),
    rep(TRUE, 5)
  )
})

test_that("the CDISC parser still refuses a decimal comma", {
  expect_warning(
    x <- as.parttime("2011-06-13T08:35:32,123", format = parse_cdisc_datetime),
    "could not be parsed"
  )
  expect_true(is.na(x))
})

test_that("a fraction of an hour gives the minute and the second", {
  withr::local_options(parttime.assume_tz_offset = 0)
  cases <- rbind(
    data.frame(text = "2011-06-13T08.5", hour = 8, min = 30, sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13T08,5", hour = 8, min = 30, sec = 0, tzhour = 0),
    data.frame(text = "20110613T08.5", hour = 8, min = 30, sec = 0, tzhour = 0),
    data.frame(text = "20110613T08,5", hour = 8, min = 30, sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13 08.5", hour = 8, min = 30, sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13T08.25", hour = 8, min = 15, sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13T08.0", hour = 8, min = 0, sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13T08.1", hour = 8, min = 6, sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13T08.35", hour = 8, min = 21, sec = 0, tzhour = 0),
    # 0.55 * 3600 is 1980.0000000000002 and 0.07 * 3600 is 252.00000000000003
    data.frame(text = "2011-06-13T08.55", hour = 8, min = 33, sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13T08.07", hour = 8, min = 4, sec = 12, tzhour = 0),
    data.frame(text = "2011-06-13T08.51", hour = 8, min = 30, sec = 36, tzhour = 0),
    data.frame(text = "2011-06-13T08.999", hour = 8, min = 59, sec = 56.4, tzhour = 0),
    data.frame(text = "2011-06-13T00.01", hour = 0, min = 0, sec = 36, tzhour = 0),
    data.frame(text = "2011-06-13T23.75Z", hour = 23, min = 45, sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13T08.5+05", hour = 8, min = 30, sec = 0, tzhour = 5),
    data.frame(text = "2011-06-13T08,5-05", hour = 8, min = 30, sec = 0, tzhour = -5)
  )
  expect_identical(
    silent_fields(cases$text),
    cbind(2011, 6, 13, cases$hour, cases$min, cases$sec, cases$tzhour)
  )
  expect_identical(
    silent_fields("2011-06-13T08.5"),
    rbind(c(2011, 6, 13, 8, 30, 0, 0))
  )
})

test_that("a fraction of a minute gives the second", {
  withr::local_options(parttime.assume_tz_offset = 0)
  cases <- rbind(
    data.frame(text = "2011-06-13T08:30.5", sec = 30, tzhour = 0),
    data.frame(text = "2011-06-13T08:30,5", sec = 30, tzhour = 0),
    data.frame(text = "20110613T0830.5", sec = 30, tzhour = 0),
    data.frame(text = "2011-06-13T08:30.0", sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13T08:30.25-05:00", sec = 15, tzhour = -5),
    data.frame(text = "2011-06-13T08:30.35", sec = 21, tzhour = 0),
    # 0.03 * 60 is 1.7999999999999998
    data.frame(text = "2011-06-13T08:30.03", sec = 1.8, tzhour = 0),
    data.frame(text = "2011-06-13T08:30.048", sec = 2.88, tzhour = 0),
    data.frame(text = "2011-06-13T08:30.2169Z", sec = 13.014, tzhour = 0)
  )
  expect_identical(
    silent_fields(cases$text),
    cbind(2011, 6, 13, 8, 30, cases$sec, cases$tzhour)
  )
})

test_that("every hundredth and thousandth of an hour is the right time", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # a hundredth of an hour is 36 seconds
  hundredths <- 0:99
  expect_identical(
    silent_fields(sprintf("2011-06-13T08.%02d", hundredths))[, 5:6],
    cbind((hundredths * 36) %/% 60, (hundredths * 36) %% 60)
  )
  # a thousandth of an hour is 36 tenths of a second
  thousandths <- 0:999
  expect_identical(
    silent_fields(sprintf("2011-06-13T08.%03d", thousandths))[, 5:6],
    cbind((thousandths * 36) %/% 600, ((thousandths * 36) %% 600) / 10)
  )
  # a hundredth of a minute is 6 tenths of a second
  expect_identical(
    silent_fields(sprintf("2011-06-13T08:30.%02d", hundredths))[, 5:6],
    cbind(30, (hundredths * 6) / 10)
  )
})

test_that("a fraction that rounds to one stays within its hour or minute", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # seventeen nines read as 1, or on some platforms (macOS) as the double just
  # below 1; either way the field must stay within its hour or minute
  expect_equal(as.numeric(".99999999999999999"), 1, tolerance = 1e-15)
  m <- silent_fields(c(
    "2011-06-13T08.99999999999999999", "2011-06-13T08:30.99999999999999999"
  ))
  expect_identical(m[, 4:5], rbind(c(8, 59), c(8, 30)))
  expect_equal(m[, 6], c(60 - 1e-9, 60 - 1e-9), tolerance = 1e-12)
  expect_true(all(m[, 6] < 60))
})

test_that("a fraction is read only after the last time component", {
  x <- c(
    "2011-06-13T08.5:30", "2011-06-13T08:30.5:15", "2011-06-13T08.", "2011-06-13T08:30.",
    "2011-06-13T.5", "2011-06-13.5"
  )
  expect_identical(
    unname(is.na(suppressWarnings(as.parttime(x)))),
    rep(TRUE, 6)
  )
})

test_that("seconds that round to 60 stay within their minute", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # the text is 60 as a double
  expect_identical(as.numeric("59.99999999999999999"), 60)
  m <- silent_fields(c(
    "2015-04-13T10:30:59.99999999999999999", "2015-04-13T10:30:59,99999999999999999",
    "20150413T103059.99999999999999999", "2015-04-13T10:30:59.99999999999999999Z"
  ))
  expect_identical(
    m,
    cbind(2015, 4, 13, 10, 30, rep(60 - 1e-9, 4), 0)
  )
  expect_identical(
    silent_fields("2015-04-13T10:30:59.99999999999999999"),
    rbind(c(2015, 4, 13, 10, 30, 60 - 1e-9, 0))
  )
})

test_that("seconds below 60 are left as they were written", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # 59.9999999999 is above the value given to seconds that round to 60, and
  # is kept
  expect_identical(
    silent_fields(c(
      "2015-04-13T10:30:59.999", "2015-04-13T10:30:59.9999999999",
      "2015-04-13T10:30:32.99999999999999999", "2015-04-13T10:30:59",
      "2015-04-13T10:30:00.0"
    ))[, 6],
    c(59.999, 59.9999999999, 33, 59, 0)
  )
})

test_that("a value that reached its unit is put a nanosecond below it", {
  expect_identical(
    cap_below(c(0, 59.5, 60, NA, 59.9999999999), 60),
    c(0, 59.5, 60 - 1e-9, NA, 59.9999999999)
  )
  # one unit for each value
  expect_identical(
    cap_below(c(3600, 60, 59, 3599), c(3600, 60, 60, 3600)),
    c(3600 - 1e-9, 60 - 1e-9, 59, 3599)
  )
  expect_identical(cap_below(numeric(0), 60), numeric(0))
  expect_identical(cap_below(NA_real_, 60), NA_real_)
  expect_identical(cap_below(60, 60), 60 - 1e-9)
})

test_that("basic ISO 8601 fraction does not backtrack into seconds", {
  withr::local_options(parttime.assume_tz_offset = NULL)

  expect_warning(
    bad <- as.parttime("20190101T1230.545.12"),
    "Values could not be parsed"
  )
  expect_identical(is.na(bad), TRUE)

  valid <- c(
    "20190101T123045.12",
    "20190101T1230.5",
    "20190101T123045,5",
    "2019-01-01T12:30.5"
  )
  expect_silent(parsed <- as.parttime(valid))
  expect_identical(
    as.character(parsed),
    c(
      "2019-01-01T12:30:45.12",
      "2019-01-01T12:30:30",
      "2019-01-01T12:30:45.5",
      "2019-01-01T12:30:30"
    )
  )
})
