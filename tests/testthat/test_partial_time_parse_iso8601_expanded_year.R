# ISO 8601 writes a year below 0000 or above 9999 with a sign and five or more
# digits, by agreement between the parties.  It is read only with
# `expanded_years = TRUE`, in the extended form or as a year alone, with five
# or six digits.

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

# The Gregorian calendar repeats every 400 years (146097 days, a whole number
# of weeks), so a date in a year of six digits is the date base R gives in the
# year 2000 + year %% 400, moved by the difference.
year_text_of <- function(year) sprintf("%s%04d", ifelse(year < 0, "-", "+"), abs(year))

test_that("ordinal and week dates in years of six digits follow the 400-year cycle", {
  skip_if_not(
    identical(format(as.Date("2008-12-29"), "%G-W%V-%u"), "2009-W01-1"),
    "this platform does not write ISO 8601 week dates"
  )
  withr::local_options(parttime.assume_tz_offset = 0)
  years <- c(104493, 123456, 999999, -999999, -123456, 100000)
  for (year in years) {
    base_year <- 2000 + year %% 400
    shift <- year - base_year
    info <- paste("year", year)

    # day 123 and day 60 (29 February in a leap year)
    for (yearday in c(123, 60, 1, 365)) {
      day <- as.POSIXlt(as.Date(sprintf("%d-01-01", base_year)) + yearday - 1)
      expect_identical(
        expanded(sprintf("%s-%03d", year_text_of(year), yearday))[1, 1:3],
        c(day$year + 1900 + shift, day$mon + 1, day$mday),
        info = info
      )
    }

    # the weekdays of week 1, week 10 and the last week, which can fall in the
    # year before or after
    first <- as.Date(sprintf("%d-01-01", base_year)) - 7
    days <- first + 0:385
    week_year <- as.integer(format(days, "%G"))
    days <- days[week_year == base_year]
    text <- paste0(year_text_of(year), format(days, "-W%V-%u"))
    keep <- format(days, "%V") %in% c("01", "10", "52", "53")
    expected <- as.POSIXlt(days[keep])
    expect_identical(
      expanded(text[keep])[, 1:3],
      cbind(expected$year + 1900 + shift, expected$mon + 1, expected$mday),
      info = info
    )

    # week 53 is impossible exactly where the base year has none
    has_53 <- format(as.Date(sprintf("%d-12-28", base_year)), "%V") == "53"
    m <- parse_iso8601_datetime(paste0(year_text_of(year), "-W53-1"), expanded_years = TRUE)
    expect_identical(attr(m, "impossible"), !has_53, info = info)
  }
})

test_that("the dates the review found wrong are converted exactly", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(
    as.character(as.parttime(c("+123456-123", "+123456-W10-1", "+123456-W10"), expanded_years = TRUE, warn = FALSE)),
    c("+123456-05-02", "+123456-03-03", "+123456-03")
  )
  # 123456 is 2256 in the 400-year cycle, which has 52 weeks
  expect_warning(
    x <- as.parttime("+123456-W53-1", expanded_years = TRUE),
    class = "parttime_impossible_date"
  )
  expect_true(is.na(x))
})

test_that("an expanded year has at most six digits", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(
    expanded(c("+999999", "-999999", "+123456", "+999999-12-31", "-999999-01"))[, 1:3],
    rbind(
      c(999999, NA, NA), c(-999999, NA, NA), c(123456, NA, NA),
      c(999999, 12, 31), c(-999999, 1, NA)
    )
  )
  # beyond the cap, and signed dates in the basic form that would otherwise be
  # read as one large year
  beyond <- c(
    "+1000000", "-1000000", "+1000000-01-01", "+1000000-W10",
    "+120190607", "+123450607", "+1234567890123456789", "+10000000000-06-07"
  )
  for (text in beyond) {
    reported <- warning_classes(x <- as.parttime(text, expanded_years = TRUE))
    expect_identical(reported, "parttime_parse_failure", info = text)
    expect_true(is.na(x), info = text)
  }
})

test_that("as.timespan() reads an expanded year when asked", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_warning(x <- as.timespan("+10000"), class = "parttime_parse_failure")
  expect_true(is.na(x))

  expect_silent(
    x <- as.timespan(
      c("+10000", "-12345-06-07", "+123456-W10", "+123456-W10-1", "2019"),
      expanded_years = TRUE
    )
  )
  expect_identical(
    crayon::strip_style(format(x, quote = FALSE)),
    c(
      "[+10000 \u2014 +10001)", "[-12345-06-07 \u2014 -12345-06-08)",
      "[+123456-03-03 \u2014 +123456-03-10)",
      "[+123456-03-03 \u2014 +123456-03-04)", "[2019 \u2014 2020)"
    )
  )
  # a week its year does not have is still impossible
  expect_warning(
    as.timespan("+123456-W53", expanded_years = TRUE),
    class = "parttime_impossible_date"
  )
  expect_error(
    as.timespan("2019", expanded_years = NA),
    class = "parttime_invalid_argument"
  )
})

test_that("the end of the timespan of 9999 is read back by as.timespan()", {
  withr::local_options(parttime.assume_tz_offset = 0)
  end_text <- as.character(end(as.timespan("9999")))
  expect_identical(end_text, "+10000")
  back <- as.timespan(end_text, expanded_years = TRUE)
  expect_identical(fields_of(start(back)), fields_of(end(as.timespan("9999"))))
})
