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
  # with no weekday too; 2020-W53 is not refused, though its days share no
  # year (see the tests of a week with no weekday below)
  expect_identical(
    attr(
      parse_iso8601_datetime(c("2019-W00", "2019-W53", "2019-W52", "2020-W53", "2019W53"), warn = FALSE),
      "impossible"
    ),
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

# A week with no weekday keeps what all seven of its days share.  Each row
# gives the week, its Monday and Sunday (as base R writes them with
# `format(as.Date(...), "%G-W%V")`), and the fields kept.
weeks <- rbind(
  # wholly inside one month
  data.frame(text = "2009-W02", monday = "2009-01-05", sunday = "2009-01-11", year = 2009, month = 1),
  data.frame(text = "2004-W13", monday = "2004-03-22", sunday = "2004-03-28", year = 2004, month = 3),
  data.frame(text = "2019-W52", monday = "2019-12-23", sunday = "2019-12-29", year = 2019, month = 12),
  data.frame(text = "2015-W53", monday = "2015-12-28", sunday = "2016-01-03", year = NA, month = NA),
  data.frame(text = "2026-W53", monday = "2026-12-28", sunday = "2027-01-03", year = NA, month = NA),
  data.frame(text = "2009W02", monday = "2009-01-05", sunday = "2009-01-11", year = 2009, month = 1),
  # across a month, in one year
  data.frame(text = "2005-W13", monday = "2005-03-28", sunday = "2005-04-03", year = 2005, month = NA),
  data.frame(text = "2009-W05", monday = "2009-01-26", sunday = "2009-02-01", year = 2009, month = NA),
  data.frame(text = "2032-W53", monday = "2032-12-27", sunday = "2033-01-02", year = NA, month = NA),
  # across a year: into the year written, and out of it
  data.frame(text = "2009-W01", monday = "2008-12-29", sunday = "2009-01-04", year = NA, month = NA),
  data.frame(text = "2009-W53", monday = "2009-12-28", sunday = "2010-01-03", year = NA, month = NA),
  data.frame(text = "2020-W53", monday = "2020-12-28", sunday = "2021-01-03", year = NA, month = NA),
  # week 1 wholly in the year written, and week 52 wholly in it
  data.frame(text = "2018-W01", monday = "2018-01-01", sunday = "2018-01-07", year = 2018, month = 1),
  data.frame(text = "2017-W52", monday = "2017-12-25", sunday = "2017-12-31", year = 2017, month = 12)
)

test_that("the table of weeks agrees with base R", {
  skip_if_not(
    identical(format(as.Date("2008-12-29"), "%G-W%V-%u"), "2009-W01-1"),
    "this platform does not write ISO 8601 week dates"
  )
  monday <- as.Date(weeks$monday)
  sunday <- as.Date(weeks$sunday)
  separated <- grepl("-", weeks$text, fixed = TRUE)
  expect_identical(
    ifelse(separated, format(monday, "%G-W%V-%u"), format(monday, "%GW%V%u")),
    paste0(weeks$text, ifelse(separated, "-1", "1"))
  )
  expect_identical(as.numeric(sunday - monday), rep(6, nrow(weeks)))
  shared_year <- format(monday, "%Y") == format(sunday, "%Y")
  shared_month <- shared_year & format(monday, "%m") == format(sunday, "%m")
  expect_identical(!is.na(weeks$year), shared_year)
  expect_identical(!is.na(weeks$month), shared_month)
})

test_that("a week with no weekday keeps the year and month its days share", {
  withr::local_options(parttime.assume_tz_offset = 0)
  resolved <- !is.na(weeks$year)
  expect_silent(x <- as.parttime(weeks$text[resolved], warn = FALSE))
  expect_identical(
    unname(as.matrix(x)),
    unname(cbind(weeks$year, weeks$month, NA, NA, NA, NA, 0)[resolved, ])
  )
  expect_identical(
    as.character(x),
    c("2009-01", "2004-03", "2019-12", "2009-01", "2005", "2009", "2018-01", "2017-12")
  )

  # the parser leaves every field unknown where the days share no year
  m <- parse_iso8601_datetime(weeks$text, warn = FALSE)
  expect_identical(unname(m[, 1:3]), unname(cbind(weeks$year, weeks$month, NA_real_)))
  expect_identical(attr(m, "unresolved_week"), !resolved)
  expect_identical(attr(m, "impossible"), rep(FALSE, nrow(weeks)))
})

test_that("a week with no weekday warns with the class parttime_week_resolution", {
  withr::local_options(parttime.assume_tz_offset = 0)
  w <- capture_warnings(x <- as.parttime("2009-W02"))
  expect_identical(length(w), 1L)
  expect_identical(
    one_line(w),
    paste(
      "A partial time cannot hold an ISO 8601 week, so a week date with no",
      "weekday keeps only what all seven days of the week share. 1 kept the",
      "year, and the month where the week is inside one ('2009-W02'). To avoid",
      "loss of datetime resolution, such partial dates are best represented as",
      "timespans. See `?timespan`."
    )
  )
  expect_identical(as.character(x), "2009-01")
  expect_warning(as.parttime("2005-W13"), class = "parttime_week_resolution")
  expect_warning(as.parttime("2005-W13"), class = "parttime_warning")

  withr::local_options(parttime.as_error = "parttime_week_resolution")
  expect_error(as.parttime("2009-W02"), class = "parttime_week_resolution")
  expect_silent(as.parttime("2009-W02", warn = FALSE))
})

test_that("a week whose days share no year is NA, with one warning per call", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # one warning names both kinds of week, and `on.na` does not report the NA
  # again
  for (text in list("2009-W01", c("2009-W01", "2009-W02"), c("2009-W02", "2020-W53", "2009-W53", "2005-W13"))) {
    reported <- warning_classes(x <- as.parttime(text))
    expect_identical(reported, "parttime_week_resolution", info = text)
  }
  w <- capture_warnings(x <- as.parttime(c("2009-W01", "2009-W02", "2009-W01", "2020-W53")))
  expect_identical(length(w), 1L)
  expect_match(
    one_line(w),
    paste0(
      "1 kept the year, and the month where the week is inside one ",
      "\\('2009-W02'\\)\\. 3 share no year and have no time, and were made NA ",
      "\\('2009-W01', '2020-W53'\\)\\."
    )
  )
  expect_identical(unname(is.na(x)), c(TRUE, FALSE, TRUE, TRUE))
  expect_match(
    one_line(capture_warnings(as.parttime("2009-W01"))),
    "keeps only what all seven days of the week share. 1 share no year and have no time, and were made NA ('2009-W01')",
    fixed = TRUE
  )

  # `on.na` does not report the week, whatever it asks for
  expect_silent(x <- as.parttime("2009-W01", on.na = "error", warn = FALSE))
  expect_true(is.na(x))
  expect_identical(
    warning_classes(as.parttime("2009-W53", on.na = "error")),
    "parttime_week_resolution"
  )
  # other values that are NA are still reported through `on.na`
  expect_identical(
    warning_classes(as.parttime(c("2009-W01", "2020-13"))),
    c("parttime_week_resolution", "parttime_parse_failure")
  )

  # a direct call of the parser warns too
  expect_warning(
    m <- parse_iso8601_datetime("2009-W01"),
    "made NA",
    class = "parttime_week_resolution"
  )
  expect_identical(attr(m, "unresolved_week"), TRUE)

  # a time written after the week is kept
  expect_identical(
    fields(c("2009-W01T10:30", "2009-W02T10:30")),
    rbind(c(NA, NA, NA, 10, 30, NA, 0), c(2009, 1, NA, 10, 30, NA, 0))
  )
})

test_that("a week date with a weekday is unchanged", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_silent(x <- as.parttime(c("2009-W53-7", "2009-W01-1", "2009-W02-1")))
  expect_identical(as.character(x), c("2010-01-03", "2008-12-29", "2009-01-05"))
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
