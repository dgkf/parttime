# Date and time fields of a clock time read at `offset` hours from UTC, once
# the offset is taken out and the fields reflowed.  The whole hours come off
# the hour and the fraction off the minute.
reflowed_utc_fields <- function(year, month, day, hour, min, offset) {
  fmat <- vctrs::field(parttime(year, month, day, hour, min, 0, 0), "pttm_mat")
  fmat[, "hour"] <- fmat[, "hour"] - offset %/% 1
  fmat[, "min"] <- fmat[, "min"] - offset %% 1 * 60
  unname(reflow_fields(fmat)[, c("year", "month", "day", "hour", "min", "sec"), drop = FALSE])
}

# The same fields by POSIXct arithmetic.
posixct_utc_fields <- function(year, month, day, hour, min, offset) {
  at <- as.POSIXlt(
    ISOdatetime(year, month, day, hour, min, 0, tz = "UTC") - offset * 3600,
    tz = "UTC"
  )
  cbind(at$year + 1900, at$mon + 1, at$mday, at$hour, at$min, at$sec)
}

test_that("reflow_fields() counts a day before the first from the month before", {
  # 05:00 on 1 October at +14:00 is 15:00 on 30 September; September has 30
  # days and October, which the value started in, has 31.
  expect_equal(
    reflowed_utc_fields(2015, 10, 1, 5, 0, 14),
    cbind(2015, 9, 30, 15, 0, 0)
  )

  cases <- rbind(
    data.frame(year = 2015, month = 5, day = 1, hour = 0, min = 0, offset = 5.75,
               utc = "2015-04-30 18:15"),
    data.frame(year = 2015, month = 3, day = 1, hour = 0, min = 30, offset = 5.75,
               utc = "2015-02-28 18:45"),
    data.frame(year = 2016, month = 3, day = 1, hour = 0, min = 30, offset = 5.75,
               utc = "2016-02-29 18:45"),
    data.frame(year = 1900, month = 3, day = 1, hour = 0, min = 30, offset = 14,
               utc = "1900-02-28 10:30"),
    data.frame(year = 2000, month = 3, day = 1, hour = 0, min = 30, offset = 14,
               utc = "2000-02-29 10:30"),
    data.frame(year = 2015, month = 1, day = 1, hour = 0, min = 30, offset = 14,
               utc = "2014-12-31 10:30"),
    data.frame(year = 2015, month = 8, day = 1, hour = 11, min = 59, offset = 12,
               utc = "2015-07-31 23:59"),
    data.frame(year = 2015, month = 12, day = 1, hour = 3, min = 0, offset = 3.5,
               utc = "2015-11-30 23:30")
  )
  utc <- as.POSIXlt(cases$utc, tz = "UTC", format = "%Y-%m-%d %H:%M")
  expect_equal(
    with(cases, reflowed_utc_fields(year, month, day, hour, min, offset)),
    cbind(utc$year + 1900, utc$mon + 1, utc$mday, utc$hour, utc$min, 0)
  )
})

test_that("reflow_fields() carries a day past the end of its own month", {
  cases <- rbind(
    data.frame(year = 2015, month = 12, day = 31, hour = 23, min = 30, offset = -12,
               utc = "2016-01-01 11:30"),
    data.frame(year = 2015, month = 2, day = 28, hour = 23, min = 30, offset = -3.5,
               utc = "2015-03-01 03:00"),
    data.frame(year = 2016, month = 2, day = 28, hour = 23, min = 30, offset = -3.5,
               utc = "2016-02-29 03:00"),
    data.frame(year = 2016, month = 2, day = 29, hour = 23, min = 30, offset = -3.5,
               utc = "2016-03-01 03:00"),
    data.frame(year = 2015, month = 9, day = 30, hour = 12, min = 0, offset = -12,
               utc = "2015-10-01 00:00"),
    data.frame(year = 2015, month = 4, day = 30, hour = 20, min = 30, offset = -3.5,
               utc = "2015-05-01 00:00")
  )
  utc <- as.POSIXlt(cases$utc, tz = "UTC", format = "%Y-%m-%d %H:%M")
  expect_equal(
    with(cases, reflowed_utc_fields(year, month, day, hour, min, offset)),
    cbind(utc$year + 1900, utc$mon + 1, utc$mday, utc$hour, utc$min, 0)
  )
})

test_that("reflow_fields() agrees with POSIXct across every month boundary", {
  # The first and the last half hour of every month of a common year, a leap
  # year and the two kinds of century year, at each offset.
  months <- expand.grid(
    year = c(1900, 2000, 2015, 2016),
    month = 1:12,
    offset = c(-12, -3.5, 0, 5.75, 14)
  )
  months$last <- lubridate::days_in_month(months$month) +
    (months$month == 2 & lubridate::leap_year(months$year))

  expect_equal(
    with(months, reflowed_utc_fields(year, month, 1, 0, 30, offset)),
    with(months, posixct_utc_fields(year, month, 1, 0, 30, offset))
  )
  expect_equal(
    with(months, reflowed_utc_fields(year, month, last, 23, 30, offset)),
    with(months, posixct_utc_fields(year, month, last, 23, 30, offset))
  )
})

test_that("reflow_fields() leaves a time inside its month alone", {
  expect_equal(
    reflowed_utc_fields(2015, 10, 15, 12, 30, 0),
    cbind(2015, 10, 15, 12, 30, 0)
  )
  expect_equal(
    reflowed_utc_fields(2015, 10, 2, 5, 0, 14),
    cbind(2015, 10, 1, 15, 0, 0)
  )
  expect_equal(
    reflowed_utc_fields(2015, 10, 30, 23, 30, -12),
    cbind(2015, 10, 31, 11, 30, 0)
  )
})

test_that("reflow_fields() keeps unknown fields unknown", {
  fmat <- vctrs::field(parttime(c(2015, NA, 2015), c(10, NA, 10), c(1, NA, NA)), "pttm_mat")
  expect_equal(reflow_fields(fmat), fmat)
  expect_equal(reflow_fields(fmat[0, , drop = FALSE]), fmat[0, , drop = FALSE])
})

test_that("assigning an hour before midnight moves into the month before", {
  pttm <- parttime(year = 2015, month = 10, day = 1, hour = 5)
  expect_silent(pttm[[1, "hour"]] <- -9)
  expect_equal(pttm[[1, "month"]], 9)
  expect_equal(pttm[[1, "day"]], 30)
  expect_equal(pttm[[1, "hour"]], 15)

  pttm <- parttime(year = 2016, month = 3, day = 1, hour = 5)
  expect_silent(pttm[[1, "hour"]] <- -1)
  expect_equal(pttm[[1, "month"]], 2)
  expect_equal(pttm[[1, "day"]], 29)
  expect_equal(pttm[[1, "hour"]], 23)
})

# The date and time fields of `x` as they are stored
stored_fields <- function(x) {
  unname(vctrs::field(x, "pttm_mat")[, c("year", "month", "day", "hour", "min", "sec")])
}

# A partial time that holds the fields as they are given, at UTC.  parttime()
# refuses a field outside its range or with a fraction, and reflow_fields() is
# what brings such a field into range after arithmetic on the fields.
unchecked_parttime <- function(year = NA, month = NA, day = NA, hour = NA, min = NA, sec = NA) {
  new_partial_time(field_matrix_of(year, month, day, hour, min, sec, 0))
}

# the date and time fields of a parsed or constructed value, reflowed
reflowed <- function(x) {
  unname(reflow_fields(vctrs::field(x, "pttm_mat"))[, c("year", "month", "day", "hour", "min", "sec"), drop = FALSE])
}

test_that("the day count of a month start has known answers and agrees with lubridate", {
  expect_identical(civil_to_days(1970, 1), 0)
  expect_identical(civil_to_days(1969, 12), -31)
  expect_identical(civil_to_days(2000, 3), 11017)
  expect_identical(civil_to_days(0, 3), -719468)
  expect_identical(civil_to_days(0, 1), -719528)
  expect_identical(civil_to_days(-1, 12), -719559)
  expect_identical(civil_to_days(numeric(0), numeric(0)), numeric(0))

  # leap years, century years and the years on either side of year 0
  grid <- expand.grid(
    year = c(-801, -400, -101, -5:5, 1582, 1600, 1700, 1899:1901, 1999:2001, 2400, 9999),
    month = 1:12
  )
  expect_identical(
    civil_to_days(grid$year, grid$month),
    as.numeric(lubridate::make_date(grid$year, grid$month, 1))
  )
})

test_that("the date of a day count agrees with base R, across year 0", {
  count <- c(seq(-1000000, 1000000, by = 997), -719528:-719100, 10957:11400, 0)
  lt <- as.POSIXlt(.Date(count), tz = "UTC")
  expect_identical(
    unname(days_to_civil(count)),
    cbind(lt$year + 1900, lt$mon + 1, lt$mday)
  )
  expect_identical(colnames(days_to_civil(0)), c("year", "month", "day"))
  expect_identical(nrow(days_to_civil(numeric(0))), 0L)

  # the two are inverses far beyond what a Date holds
  far <- c(-4e15, -1e12, 1e12, 4e15)
  civil <- days_to_civil(far)
  expect_identical(civil_to_days(civil[, "year"], civil[, "month"]) + civil[, "day"] - 1, far)
})

test_that("reflow_fields() carries a day by any number of days", {
  # 2019-01-01 at day n is n - 1 days later
  ahead <- c(60, 70, 366, 1000, 36525, 1e6, 1e7, 1e9, 0, -1, -59, -365, -1000, -1e6, -1e9)
  at <- as.POSIXlt(.Date(as.numeric(as.Date("2019-01-01")) + ahead - 1), tz = "UTC")
  expect_identical(
    reflowed(unchecked_parttime(2019, 1, ahead)),
    cbind(at$year + 1900, at$mon + 1, at$mday, NA_real_, NA_real_, NA_real_)
  )

  # from the end of a leap February and of a century February
  expect_identical(reflowed(unchecked_parttime(2016, 2, 60))[, 1:3], c(2016, 3, 31))
  expect_identical(reflowed(unchecked_parttime(1900, 2, 60))[, 1:3], c(1900, 4, 1))
  expect_identical(reflowed(unchecked_parttime(2000, 2, 60))[, 1:3], c(2000, 3, 31))
  expect_identical(reflowed(unchecked_parttime(0, 3, 0))[, 1:3], c(0, 2, 29))
  expect_identical(reflowed(unchecked_parttime(0, 1, 0))[, 1:3], c(-1, 12, 31))
  expect_identical(reflowed(unchecked_parttime(-1, 12, 32))[, 1:3], c(0, 1, 1))
})

test_that("reflow_fields() brings the month into range before it counts the day", {
  # month 14 of 2019 is February 2020, a leap February
  expect_identical(reflowed(unchecked_parttime(2019, 14, 29))[, 1:3], c(2020, 2, 29))
  expect_identical(reflowed(unchecked_parttime(2019, 14, 30))[, 1:3], c(2020, 3, 1))
  # month 0 is December of the year before, so month -10 of 2021 is February 2020
  expect_identical(reflowed(unchecked_parttime(2021, -10, 29))[, 1:3], c(2020, 2, 29))
  expect_identical(reflowed(unchecked_parttime(2021, -10, 30))[, 1:3], c(2020, 3, 1))
  # 1e9 + 2 months are 83333333 years and month 6, and the 31st of June is the 1st of July
  expect_identical(reflowed(unchecked_parttime(2019, 1e9 + 2, 31))[, 1:3], c(83335352, 7, 1))
})

test_that("assignment into the field matrix carries a day past the next month", {
  x <- as.parttime("2019-01-02")
  x[, "day"] <- 70
  expect_identical(unname(vctrs::field(x, "pttm_mat")[, c("year", "month", "day")]), c(2019, 3, 11))

  x <- as.parttime("2019-01-02")
  x[, "day"] <- 60
  expect_identical(unname(vctrs::field(x, "pttm_mat")[, c("year", "month", "day")]), c(2019, 3, 1))

  x <- as.parttime("2019-01-02T03:00:00")
  x[, "hour"] <- 2000
  expect_identical(
    unname(vctrs::field(x, "pttm_mat")[, c("year", "month", "day", "hour")]),
    c(2019, 3, 26, 8)
  )
})

test_that("reflow_fields() does the same work whatever the size of the carry", {
  # a carry of 1e7 or 1e15 days costs one pass, as a carry of one day does
  expect_identical(reflowed(unchecked_parttime(2019, 1, 1e7))[, 1:3], c(29398, 1, 25))
  expect_identical(reflowed(unchecked_parttime(2019, 1, 31, 1e9))[, 1:4], c(116098, 7, 16, 16))

  many <- vctrs::field(unchecked_parttime(2019, 1, c(rep(31, 999), 1e15)), "pttm_mat")
  carried <- reflow_fields(many)
  expect_identical(carried[1:999, ], many[1:999, ])
  expect_identical(
    civil_to_days(carried[1000, "year"], carried[1000, "month"]) + carried[1000, "day"] - 1,
    civil_to_days(2019, 1) + 1e15 - 1
  )
})

test_that("reflow_fields() stops for a value it cannot carry exactly", {
  fmat <- vctrs::field(as.parttime(c("2019-01-31T10:20:30", "2019-06-15T10:20:30")), "pttm_mat")
  for (field in c("year", "month", "day", "hour", "min", "sec")) {
    for (value in c(Inf, -Inf, 2^52 + 2, -1e17, 2.9e17)) {
      beyond <- fmat
      beyond[2, field] <- value
      expect_error(reflow_fields(beyond), "too large to carry over exactly", info = paste(field, value))
      expect_error(reflow_fields(beyond, days = 0), "too large to carry over exactly", info = paste(field, value))
    }
  }

  # each field within the bound, and the count of days past it
  beyond <- fmat
  beyond[2, "day"] <- 2^52
  expect_error(reflow_fields(beyond), "too large to carry over exactly")
  beyond <- fmat
  beyond[2, "year"] <- 2^50
  expect_error(reflow_fields(beyond), "too large to carry over exactly")

  # a year that large with no day to count is only a year
  beyond[2, c("day", "hour", "min", "sec")] <- NA
  expect_identical(reflow_fields(beyond), beyond)

  fraction <- fmat
  fraction[2, "month"] <- 1.5
  expect_error(reflow_fields(fraction), "fraction")
  fraction <- fmat
  fraction[2, "year"] <- 2019.5
  expect_error(reflow_fields(fraction), "fraction")
})

test_that("reflow_fields() returns rows in range, an empty matrix and a missing row as they are", {
  fmat <- vctrs::field(as.parttime(c("2019-01-31T10:20:30", "2016-02-29T23:59:59.5", "2019", NA)), "pttm_mat")
  expect_identical(reflow_fields(fmat), fmat)
  expect_identical(reflow_fields(fmat[0, , drop = FALSE]), fmat[0, , drop = FALSE])
  expect_identical(reflow_fields(fmat[4, , drop = FALSE]), fmat[4, , drop = FALSE])
  expect_identical(reflow_fields(fmat[1, , drop = FALSE]), fmat[1, , drop = FALSE])
})

test_that("an unknown field absorbs a carry and the known fields keep their remainder", {
  cases <- rbind(
    # 30 hours past 10:00 of an unknown day
    data.frame(year = 2003, month = 12, day = NA, hour = 40, min = 15, sec = 17,
               to_year = 2003, to_month = 12, to_day = NA, to_hour = 16, to_min = 15, to_sec = 17),
    # seconds below an unknown minute
    data.frame(year = 2003, month = 12, day = 15, hour = 13, min = NA, sec = 77,
               to_year = 2003, to_month = 12, to_day = 15, to_hour = 13, to_min = NA, to_sec = 17),
    # minutes below an unknown hour, which passes nothing to the day
    data.frame(year = 2003, month = 12, day = 15, hour = NA, min = 6000, sec = 0,
               to_year = 2003, to_month = 12, to_day = 15, to_hour = NA, to_min = 0, to_sec = 0),
    # a time with no date
    data.frame(year = NA, month = NA, day = NA, hour = -1, min = 75, sec = NA,
               to_year = NA, to_month = NA, to_day = NA, to_hour = 0, to_min = 15, to_sec = NA),
    # hours into a known day of an unknown month
    data.frame(year = 2003, month = NA, day = 15, hour = 49, min = NA, sec = NA,
               to_year = 2003, to_month = NA, to_day = 17, to_hour = 1, to_min = NA, to_sec = NA),
    # a day that no month holds, in an unknown month
    data.frame(year = 2003, month = NA, day = 31, hour = 24, min = NA, sec = NA,
               to_year = 2003, to_month = NA, to_day = NA, to_hour = 0, to_min = NA, to_sec = NA),
    # months into an unknown year
    data.frame(year = NA, month = 14, day = 15, hour = NA, min = NA, sec = NA,
               to_year = NA, to_month = 2, to_day = 15, to_hour = NA, to_min = NA, to_sec = NA),
    # a day into the next year when the year is unknown
    data.frame(year = NA, month = 12, day = 31, hour = 25, min = NA, sec = NA,
               to_year = NA, to_month = 1, to_day = 1, to_hour = 1, to_min = NA, to_sec = NA)
  )
  given <- as.matrix(cases[, c("year", "month", "day", "hour", "min", "sec")])
  storage.mode(given) <- "numeric"
  expected <- as.matrix(cases[, paste0("to_", c("year", "month", "day", "hour", "min", "sec"))])
  storage.mode(expected) <- "numeric"

  expect_identical(
    unname(reflow_fields(cbind(given, tzhour = 0))[, 1:6]),
    unname(expected)
  )
})

test_that("a fraction is passed down from a known field and absorbed by an unknown one", {
  fmat <- vctrs::field(unchecked_parttime(2019, 1, c(1.5, 1.5, NA), c(10, NA, 10.5), c(NA, 30.5, 20), c(10, 10, NA)), "pttm_mat")
  expect_identical(
    unname(reflow_fields(fmat)[, 1:6]),
    rbind(
      c(2019, 1, 1, 22, NA, 10),
      c(2019, 1, 1, NA, 30, 40),
      c(2019, 1, NA, 10, 50, NA)
    )
  )
})

test_that("with the year unknown, a day keeps what every year agrees on", {
  cases <- rbind(
    data.frame(month = 2, day = 29, to_month = 2, to_day = 29),
    data.frame(month = 2, day = 30, to_month = 3, to_day = NA),
    data.frame(month = 2, day = 60, to_month = NA, to_day = NA),
    data.frame(month = 3, day = 0, to_month = 2, to_day = NA),
    data.frame(month = 3, day = 32, to_month = 4, to_day = 1),
    data.frame(month = 1, day = 0, to_month = 12, to_day = 31),
    data.frame(month = 1, day = 59, to_month = 2, to_day = 28),
    data.frame(month = 1, day = 60, to_month = NA, to_day = NA),
    data.frame(month = 12, day = 32, to_month = 1, to_day = 1),
    data.frame(month = 12, day = 90, to_month = 2, to_day = 28),
    data.frame(month = 3, day = 367, to_month = 3, to_day = NA),
    data.frame(month = 3, day = 306, to_month = 12, to_day = 31),
    data.frame(month = 1, day = 400, to_month = 2, to_day = NA),
    data.frame(month = 7, day = 31, to_month = 7, to_day = 31)
  )
  carried <- reflow_fields(vctrs::field(unchecked_parttime(NA, cases$month, cases$day), "pttm_mat"))
  expect_identical(unname(carried[, "year"]), rep(NA_real_, nrow(cases)))
  expect_identical(unname(carried[, c("month", "day")]), unname(as.matrix(cases[, c("to_month", "to_day")])))

  # many rows that share few cases
  many <- vctrs::field(unchecked_parttime(NA, rep(c(12, 2), 5000), rep(c(32, 30), 5000)), "pttm_mat")
  carried <- reflow_fields(many)
  expect_identical(unname(carried[, "month"]), rep(c(1, 3), 5000))
  expect_identical(unname(carried[, "day"]), rep(c(1, NA), 5000))
})

test_that("to_gmt() keeps the known fields of a value with an unknown field above them", {
  expect_warning(
    x <- as.parttime(
      c("2003-12--T13:15:17", "2003-12-15T13:-:17", "-----T07:15", "--12-31T23:15", "2003---15T01:30"),
      format = parse_cdisc_datetime
    ),
    "experimental"
  )

  tz(x) <- 120
  expect_identical(
    stored_fields(to_gmt(x)),
    rbind(
      c(2003, 12, NA, 11, 15, 17),
      c(2003, 12, 15, 11, NA, 17),
      c(NA, NA, NA, 5, 15, NA),
      c(NA, 12, 31, 21, 15, NA),
      c(2003, NA, 14, 23, 30, NA)
    )
  )
  expect_identical(unname(tz(to_gmt(x))), rep(0, 5))

  # behind UTC, across midnight and the end of the year; the second value has
  # no minute for the 30 minutes of the offset to move, so it is left at its
  # own offset
  tz(x) <- -330
  expect_identical(
    stored_fields(to_gmt(x)),
    rbind(
      c(2003, 12, NA, 18, 45, 17),
      c(2003, 12, 15, 13, NA, 17),
      c(NA, NA, NA, 12, 45, NA),
      c(NA, 1, 1, 4, 45, NA),
      c(2003, NA, 15, 7, 0, NA)
    )
  )
  expect_identical(unname(tz(to_gmt(x))), c(0, -330, 0, 0, 0))
})

test_that("reflow_fields() flattens a difference of fields into days when asked", {
  x <- vctrs::field(as.parttime("2019-06-23T04:33:21.123"), "pttm_mat")
  y <- vctrs::field(as.parttime("2018-02-08T12:59:28.987"), "pttm_mat")
  fields <- c("year", "month", "day", "hour", "min", "sec")

  # 1 year, 4 months, 15 days less 8:26:07.864
  expect_equal(unname(reflow_fields(x - y)[, fields]), c(1, 4, 14, 15, 33, 52.136))

  # a year of 365 days and January to March, 90 days
  expect_equal(unname(reflow_fields(x - y, days = 0)[, fields]), c(NA, NA, 469, 15, 33, 52.136))
  expect_equal(unname(reflow_fields(x - y, days = 3)[, fields]), c(NA, NA, 472, 15, 33, 52.136))
  # six hours more for each year
  expect_equal(unname(reflow_fields(x - y, days = TRUE)[, fields]), c(NA, NA, 469, 21, 33, 52.136))

  # without a year or a month there is nothing to flatten
  unknown <- x - y
  unknown[, "month"] <- NA
  expect_equal(unname(reflow_fields(unknown, days = 0)[, fields]), c(NA, NA, 14, 15, 33, 52.136))
})

test_that("reflow_fields() keeps seconds in [0, 60) for tiny negative values", {
  withr::local_options(parttime.assume_tz_offset = NULL)

  x <- as.parttime("2020-01-01T00:01:00")
  second(x) <- 0.3 - 0.1 - 0.2
  expect_identical(as.character(x), "2020-01-01T00:01:00")
  expect_identical(
    fields_of(x),
    matrix(c(2020, 1, 1, 0, 1, 0, 0), nrow = 1, dimnames = list(NULL, field_names))
  )

  x2 <- as.parttime("2020-01-01T00:01:00")
  second(x2) <- -1e-16
  expect_identical(as.character(x2), "2020-01-01T00:01:00")

  x3 <- as.parttime("2020-01-01T00:00:00")
  second(x3) <- -1e-16
  expect_identical(as.character(x3), "2020-01-01T00:00:00")

  tiny <- c(-10^seq(-17, -14, length.out = 40), -4e-15)
  grid <- rep(as.parttime("2020-01-01T00:01:00"), length(tiny))
  second(grid) <- tiny
  secs <- unname(grid[, "sec"])
  expect_true(all(secs >= 0 & secs < 60))
  expect_silent(roundtrip <- as.parttime(as.matrix(grid)))
  expect_identical(is.na(roundtrip), rep(FALSE, length(tiny)))
})

test_that("month_days() counts February of an unknown year as a leap February", {
  x <- cbind(year = c(NA, 2021, 2024, NA, 2021), month = c(2, 2, 2, 6, 14))
  expect_identical(month_days(x), c(29, 28, 29, 30, 28))
})

test_that("floor_divmod() gives a quotient and a remainder in [0, m) that agree", {
  x <- c(-1e-16, 0.3 - 0.1 - 0.2, -4e-15, 0, 59.5, 60, 60 - 7.105427357601002e-15,
         -60, -61.25, 125, 1e9 + 0.5, NA)
  out <- floor_divmod(x, 60)
  expect_identical(out$quotient, c(0, 0, -1, 0, 0, 1, 0, -1, -2, 2, 16666666, NA))
  expect_identical(
    out$remainder,
    c(0, 0, 60 - 4e-15, 0, 59.5, 0, 60 - 7.105427357601002e-15, 0, 58.75, 5, 40.5, NA)
  )
  ok <- !is.na(x)
  expect_true(all(out$remainder[ok] >= 0 & out$remainder[ok] < 60))
  # exact up to the rounding of a remainder next to 0 or 60
  expect_equal(out$quotient[ok] * 60 + out$remainder[ok], x[ok], tolerance = 1e-14)

  # -1e-16 + 1 rounds to the largest double below 1, which is in [0, 1)
  frac <- floor_divmod(c(-1e-16, 2.75, -2.75), 1)
  expect_identical(frac$quotient, c(-1, 2, -3))
  expect_identical(frac$remainder, c(1 - 2^-53, 0.75, 0.25))
})
