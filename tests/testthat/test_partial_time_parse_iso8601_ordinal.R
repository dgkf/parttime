# Which values the parser gives back as missing, without the warning that says so.
refused <- function(x) {
  unname(is.na(suppressWarnings(as.parttime(x))))
}

# The month and day of every day of a year, counted from the month lengths.
month_lengths <- function(leap) {
  c(31, if (leap) 29 else 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
}

test_that("every day of a year is read from its ordinal date", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # 2016 and 2000 are leap years; 2015 and 1900 are not
  years <- rbind(
    data.frame(year = 2016, leap = TRUE),
    data.frame(year = 2015, leap = FALSE),
    data.frame(year = 2000, leap = TRUE),
    data.frame(year = 1900, leap = FALSE)
  )
  for (i in seq_len(nrow(years))) {
    lengths <- month_lengths(years$leap[i])
    n <- sum(lengths)
    expect_identical(n, if (years$leap[i]) 366 else 365)
    expected <- cbind(
      rep(years$year[i], n), rep(1:12, lengths), sequence(lengths),
      NA, NA, NA, 0
    )
    # with and without the separator
    for (pattern in c("%04d-%03d", "%04d%03d")) {
      expect_silent(x <- as.parttime(sprintf(pattern, years$year[i], seq_len(n))))
      expect_identical(unname(as.matrix(x)), expected)
    }
  }
})

test_that("a day of the year outside the year is not parsed", {
  expect_identical(
    refused(c(
      "2015-000", "2015-366", "2015-367", "2015-400", "2016-000", "2016-367",
      "2015000", "2015366", "2016367"
    )),
    rep(TRUE, 9)
  )
  expect_identical(
    refused(c("2015-001", "2015-360", "2015-365", "2016-366", "2015360", "2016366")),
    rep(FALSE, 6)
  )
})

test_that("an ordinal date keeps the time and offset written after it", {
  expect_identical(
    unname(as.matrix(as.parttime(c("2019-360T10:30:15-05:00", "2019360T103015Z")))),
    rbind(c(2019, 12, 26, 10, 30, 15, -5), c(2019, 12, 26, 10, 30, 15, 0))
  )
})

test_that("ordinal dates among other values keep their places", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- c("2019-360", NA, "2015-366", "2019-12-26")
  expect_identical(refused(x), c(FALSE, TRUE, TRUE, FALSE))
  expect_identical(
    unname(as.matrix(suppressWarnings(as.parttime(x))))[, 1:3],
    rbind(c(2019, 12, 26), c(NA, NA, NA), c(NA, NA, NA), c(2019, 12, 26))
  )
  expect_identical(
    unname(as.matrix(as.parttime("2019-360"))),
    rbind(c(2019, 12, 26, NA, NA, NA, 0))
  )
})

test_that("an ordinal date in a year before 0000 is converted", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # -0044 is a leap year by the Gregorian rule and -0045 is not
  expect_identical(
    unname(as.matrix(as.parttime(c(
      "-0044-060", "-0044-061", "-0044-366", "-0045-060", "-0045-365", "0000-060"
    ))))[, 1:3],
    rbind(
      c(-44, 2, 29), c(-44, 3, 1), c(-44, 12, 31), c(-45, 3, 1), c(-45, 12, 31),
      c(0, 2, 29)
    )
  )
  expect_identical(refused(c("-0045-366", "-0044-366")), c(TRUE, FALSE))

  # every day from year -0003 to year 0002, against base R's calendar
  days <- as.Date("0000-01-01") + -1000:1000
  expected <- as.POSIXlt(days)
  year <- expected$year + 1900
  expect_identical(range(year), c(-3, 2))
  text <- sprintf(
    "%s%04d-%03d", ifelse(year < 0, "-", ""), abs(year), expected$yday + 1L
  )
  expect_silent(x <- as.parttime(text))
  expect_identical(
    unname(as.matrix(x))[, 1:3],
    cbind(expected$year + 1900, expected$mon + 1, expected$mday)
  )
})
