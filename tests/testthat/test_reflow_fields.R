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
