# Which values the parser gives back as missing, without the warning that says so.
refused <- function(x) {
  unname(is.na(suppressWarnings(as.parttime(x))))
}

fields <- function(x) {
  unname(as.matrix(suppressWarnings(as.parttime(x))))
}

# Each date is the one that base R writes as that week date:
# `format(as.Date("2008-12-29"), "%G-W%V-%u")` is "2009-W01-1".  The rows at a
# turn of the year are the ones where the ISO 8601 year is not the calendar
# year.
week_dates <- rbind(
  data.frame(text = "2006-W02-5", year = 2006, month = 1, day = 13),
  data.frame(text = "2009-W01-1", year = 2008, month = 12, day = 29),
  data.frame(text = "2020-W53-7", year = 2021, month = 1, day = 3),
  data.frame(text = "2009-W53-7", year = 2010, month = 1, day = 3),
  data.frame(text = "2008-W01-1", year = 2007, month = 12, day = 31),
  data.frame(text = "2004-W53-6", year = 2005, month = 1, day = 1),
  data.frame(text = "2005-W52-7", year = 2006, month = 1, day = 1),
  data.frame(text = "1999-W52-6", year = 2000, month = 1, day = 1),
  data.frame(text = "2006-W01-1", year = 2006, month = 1, day = 2),
  data.frame(text = "2008-W52-7", year = 2008, month = 12, day = 28),
  data.frame(text = "2009-W53-4", year = 2009, month = 12, day = 31),
  data.frame(text = "2016-W09-1", year = 2016, month = 2, day = 29),
  data.frame(text = "2020-W53-1", year = 2020, month = 12, day = 28),
  # the form without separators
  data.frame(text = "2006W025", year = 2006, month = 1, day = 13),
  data.frame(text = "2009W011", year = 2008, month = 12, day = 29),
  data.frame(text = "2020W537", year = 2021, month = 1, day = 3)
)

test_that("a week date is converted by the ISO 8601 rule", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_silent(x <- as.parttime(week_dates$text))
  expect_identical(
    unname(as.matrix(x)),
    cbind(week_dates$year, week_dates$month, week_dates$day, NA, NA, NA, 0)
  )
})

test_that("the table of week dates agrees with base R", {
  skip_if_not(
    identical(format(as.Date("2008-12-29"), "%G-W%V-%u"), "2009-W01-1"),
    "this platform does not write ISO 8601 week dates"
  )
  dates <- as.Date(sprintf(
    "%04d-%02d-%02d", week_dates$year, week_dates$month, week_dates$day
  ))
  separated <- grepl("-", week_dates$text, fixed = TRUE)
  expect_identical(
    ifelse(separated, format(dates, "%G-W%V-%u"), format(dates, "%GW%V%u")),
    week_dates$text
  )
})

test_that("every day of 46 years is read back from its week date", {
  # The text is written by base R, which shares nothing with the parser.
  skip_if_not(
    identical(format(as.Date("2008-12-29"), "%G-W%V-%u"), "2009-W01-1"),
    "this platform does not write ISO 8601 week dates"
  )
  withr::local_options(parttime.assume_tz_offset = 0)
  days <- seq(as.Date("1990-01-01"), as.Date("2035-12-31"), by = "day")
  expected <- as.POSIXlt(days)
  for (pattern in c("%G-W%V-%u", "%GW%V%u")) {
    expect_silent(x <- as.parttime(format(days, pattern)))
    expect_identical(
      unname(as.matrix(x))[, 1:3],
      cbind(expected$year + 1900, expected$mon + 1, expected$mday)
    )
  }
})

test_that("a week its year does not have is not parsed", {
  # 2019 has 52 weeks and 2020 has 53
  expect_identical(
    refused(c(
      "2019-W00-1", "2019-W53-1", "2019-W54-1", "2019-W52-7", "2019-W01-1",
      "2020-W00-7", "2020-W53-1", "2020-W53-7", "2020-W54-1", "2019W001",
      "2019W531"
    )),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE)
  )
  # with no weekday too
  expect_identical(
    refused(c("2019-W00", "2019-W53", "2019-W52", "2020-W53", "2019W53")),
    c(TRUE, TRUE, FALSE, FALSE, TRUE)
  )
})

test_that("week 53 is read in the years that have one, and in no other", {
  # 28 December is always in the last week of its year
  years <- 1990:2035
  has_53 <- format(as.Date(sprintf("%d-12-28", years)), "%V") == "53"
  expect_identical(
    years[has_53],
    c(1992L, 1998L, 2004L, 2009L, 2015L, 2020L, 2026L, 2032L)
  )
  expect_identical(refused(sprintf("%d-W53-1", years)), !has_53)
  expect_identical(refused(sprintf("%d-W52-7", years)), rep(FALSE, length(years)))
  expect_identical(refused(sprintf("%d-W00-1", years)), rep(TRUE, length(years)))
})

test_that("a weekday outside 1 to 7 is not parsed", {
  expect_identical(
    refused(c("2019-W01-0", "2019-W01-8", "2019-W01-9", "2019W010", "2019W018")),
    rep(TRUE, 5)
  )
  expect_identical(refused(sprintf("2019-W01-%d", 1:7)), rep(FALSE, 7))
  expect_identical(
    fields(sprintf("2019-W01-%d", 1:7))[, 1:3],
    cbind(c(2018, rep(2019, 6)), c(12, rep(1, 6)), c(31, 1:6))
  )
})

test_that("a refused week is reported once, through `on.na`", {
  for (x in c("2019-W53-1", "2019-W00-1", "2019-W53", "2019-W00")) {
    reported <- capture_warnings(out <- as.parttime(x))
    expect_identical(length(reported), 1L)
    expect_match(reported, "name no real date-time")
    expect_true(is.na(out))

    expect_silent(out <- as.parttime(x, on.na = "suppress"))
    expect_true(is.na(out))
    expect_error(as.parttime(x, on.na = "error"), class = "parttime_impossible_date")
    expect_silent(m <- parse_iso8601_datetime(x))
    expect_true(all(is.na(m)))
  }
})

test_that("a week with no weekday keeps the year as written, with a warning", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_warning(x <- as.parttime("2005-W13"), "loss of datetime resolution")
  expect_identical(unname(as.matrix(x)), rbind(c(2005, NA, NA, NA, NA, NA, 0)))

  # week 1 of 2009 begins in 2008 and week 53 of 2020 ends in 2021
  expect_silent(x <- as.parttime(c("2009-W01", "2020-W53", "2005W13"), warn = FALSE))
  expect_identical(
    unname(as.matrix(x)),
    cbind(c(2009, 2020, 2005), NA, NA, NA, NA, NA, 0)
  )
})

test_that("a week date keeps the time and offset written after it", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(
    fields(c(
      "2009-W01-1T10:30", "2009W011T1030", "2020-W53-7T23:59:59+05:30",
      "2006-W02-5 08"
    )),
    rbind(
      c(2008, 12, 29, 10, 30, NA, 0),
      c(2008, 12, 29, 10, 30, NA, 0),
      c(2021, 1, 3, 23, 59, 59, 5.5),
      c(2006, 1, 13, 8, NA, NA, 0)
    )
  )
})

test_that("week dates among other values keep their places", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- c("2006-W02-5", NA, "2019-W53-1", "2006-01-13", "2006-013", "2009-W01-1")
  expect_identical(refused(x), c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_identical(
    fields(x)[, 1:3],
    rbind(
      c(2006, 1, 13), c(NA, NA, NA), c(NA, NA, NA), c(2006, 1, 13),
      c(2006, 1, 13), c(2008, 12, 29)
    )
  )
  expect_identical(fields("2009-W01-1")[, 1:3], c(2008, 12, 29))
  expect_identical(length(as.parttime(character(0))), 0L)
})

test_that("a week with no weekday is the span of its seven days", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # 2019 has 52 weeks and no year has a week 00
  expect_warning(
    x <- as.timespan(c(
      "2005-W13", "2004-W13", "2009-W01", "2020-W53", "2005W13", "2019-W53",
      "2019-W00"
    )),
    "Values that name no real date-time were made NA (2 of 7 (28.6%))",
    fixed = TRUE
  )
  expect_identical(unname(is.na(x)), c(rep(FALSE, 5), TRUE, TRUE))
  expect_identical(
    crayon::strip_style(format(x[1:5], quote = FALSE)),
    c(
      "[2005-03-28 — 2005-04-04)", "[2004-03-22 — 2004-03-29)",
      "[2008-12-29 — 2009-01-05)", "[2020-12-28 — 2021-01-04)",
      "[2005-03-28 — 2005-04-04)"
    )
  )
})

test_that("a week date in a year before 0000 is converted", {
  skip_if_not(
    identical(format(as.Date("2008-12-29"), "%G-W%V-%u"), "2009-W01-1"),
    "this platform does not write ISO 8601 week dates"
  )
  withr::local_options(parttime.assume_tz_offset = 0)
  # every day from year -0003 to year 0002, against base R's calendar
  days <- as.Date("0000-01-01") + -1000:1000
  expected <- as.POSIXlt(days)
  week_year <- as.integer(format(days, "%G"))
  text <- sprintf(
    "%s%04d-W%s",
    ifelse(week_year < 0, "-", ""), abs(week_year), format(days, "%V-%u")
  )
  expect_identical(text[days == as.Date("0000-01-01")], "-0001-W52-6")
  expect_silent(x <- as.parttime(text))
  expect_identical(
    unname(as.matrix(x))[, 1:3],
    cbind(expected$year + 1900, expected$mon + 1, expected$mday)
  )
})
