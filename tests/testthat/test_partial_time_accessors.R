test_that("partial_time accessor functions extract field data", {
  expect_silent(withr::with_options(list(parttime.assume_tz_offset = 0), {
    pttms <- as.parttime(iso8601_dates, warn = FALSE)
  }))

  # year
  expect_equal(names(year(pttms)), as.character(iso8601_dates))
  expect_equal(unname(year(pttms)), c(NA, 2000 + 1:14))

  # month
  expect_equal(names(month(pttms)), as.character(iso8601_dates))
  expect_equal(unname(month(pttms)), c(NA, NA, 3, 4, 3, 6, 7, 8, 9, 10, 11, 12, 1, 2, 3))

  # day
  expect_equal(names(day(pttms)), as.character(iso8601_dates))
  expect_equal(unname(day(pttms)), c(NA, NA, 4, 5, NA, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16))

  # mday  (month-day)
  expect_equal(names(mday(pttms)), as.character(iso8601_dates))
  expect_equal(unname(mday(pttms)), c(NA, NA, 4, 5, NA, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16))

  # hour
  expect_equal(names(hour(pttms)), as.character(iso8601_dates))
  expect_equal(unname(hour(pttms)), c(NA, NA, NA, NA, NA, NA, 9, 10, 11, 12, 13, 14, 15, 16, 17))

  # minute
  expect_equal(names(minute(pttms)), as.character(iso8601_dates))
  expect_equal(unname(minute(pttms)), c(NA, NA, NA, NA, NA, NA, NA, 11, 12, 13, 14, 15, 16, 17, 18))

  # second
  expect_equal(names(second(pttms)), as.character(iso8601_dates))
  expect_equal(unname(second(pttms)), c(NA, NA, NA, NA, NA, NA, NA, NA, 13.014, 14.000, 15.016, 16.017, 17.018, 18.019, 19.020))

  # tz
  expect_equal(names(tz(pttms)), as.character(iso8601_dates))
  expect_equal(unname(tz(pttms)), c(NA, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 420, 450, 480))

  # tz when the option is unset, which assumes UTC
  expect_silent(withr::with_options(list(parttime.assume_tz_offset = NULL), {
    pttms <- as.parttime(iso8601_dates, warn = FALSE)
  }))

  expect_equal(names(tz(pttms)), as.character(iso8601_dates))
  expect_equal(unname(tz(pttms)), c(NA, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 420, 450, 480))

  # tz after interpretting without assumptive timezone
  expect_silent(withr::with_options(list(parttime.assume_tz_offset = NA), {
    pttms <- as.parttime(iso8601_dates, warn = FALSE)
  }))

  expect_equal(names(tz(pttms)), as.character(iso8601_dates))
  expect_equal(unname(tz(pttms)), c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, 0, 420, 450, 480))

  # tz after interpretting with non-0 assumptive timezone
  expect_silent(withr::with_options(list(parttime.assume_tz_offset = 120), {
    pttms <- as.parttime(iso8601_dates, warn = FALSE)
  }))

  expect_equal(names(tz(pttms)), as.character(iso8601_dates))
  expect_equal(unname(tz(pttms)), c(NA, 120, 120, 120, 120, 120, 120, 120, 120, 120, 120, 0, 420, 450, 480))
})

# the date and time fields of `x`, without the offset or the row names
datetime_fields <- function(x) {
  unname(vctrs::field(x, "pttm_mat")[, c("year", "month", "day", "hour", "min", "sec"), drop = FALSE])
}

assign_field <- function(setter, x, value) {
  getExportedValue("parttime", setter)(x, value)
}

test_that("a replacement accessor carries an out-of-range value into the fields above", {
  cases <- rbind(
    data.frame(setter = "year<-", start = "2019-01-31T10:20:30", value = 0,
               year = 0, month = 1, day = 31, hour = 10, min = 20, sec = 30),
    data.frame(setter = "year<-", start = "2019-01-31T10:20:30", value = -1,
               year = -1, month = 1, day = 31, hour = 10, min = 20, sec = 30),
    # 29 February does not exist in 2019
    data.frame(setter = "year<-", start = "2016-02-29T10:20:30", value = 2019,
               year = 2019, month = 3, day = 1, hour = 10, min = 20, sec = 30),
    data.frame(setter = "month<-", start = "2019-01-31T10:20:30", value = 13,
               year = 2020, month = 1, day = 31, hour = 10, min = 20, sec = 30),
    data.frame(setter = "month<-", start = "2019-01-31T10:20:30", value = 0,
               year = 2018, month = 12, day = 31, hour = 10, min = 20, sec = 30),
    data.frame(setter = "month<-", start = "2019-01-15T10:20:30", value = -1,
               year = 2018, month = 11, day = 15, hour = 10, min = 20, sec = 30),
    data.frame(setter = "month<-", start = "2019-01-31T10:20:30", value = 70,
               year = 2024, month = 10, day = 31, hour = 10, min = 20, sec = 30),
    data.frame(setter = "month<-", start = "2019-01-31T10:20:30", value = -1000,
               year = 1935, month = 8, day = 31, hour = 10, min = 20, sec = 30),
    # the 31st of a shorter month counts on into the next
    data.frame(setter = "month<-", start = "2019-01-31T10:20:30", value = 2,
               year = 2019, month = 3, day = 3, hour = 10, min = 20, sec = 30),
    data.frame(setter = "month<-", start = "2020-01-31T10:20:30", value = 2,
               year = 2020, month = 3, day = 2, hour = 10, min = 20, sec = 30),
    data.frame(setter = "day<-", start = "2019-01-31T10:20:30", value = 0,
               year = 2018, month = 12, day = 31, hour = 10, min = 20, sec = 30),
    data.frame(setter = "day<-", start = "2019-01-31T10:20:30", value = -1,
               year = 2018, month = 12, day = 30, hour = 10, min = 20, sec = 30),
    data.frame(setter = "day<-", start = "2019-01-31T10:20:30", value = 32,
               year = 2019, month = 2, day = 1, hour = 10, min = 20, sec = 30),
    data.frame(setter = "day<-", start = "2019-01-31T10:20:30", value = 70,
               year = 2019, month = 3, day = 11, hour = 10, min = 20, sec = 30),
    data.frame(setter = "day<-", start = "2020-01-31T10:20:30", value = 70,
               year = 2020, month = 3, day = 10, hour = 10, min = 20, sec = 30),
    data.frame(setter = "day<-", start = "2019-01-31T10:20:30", value = 1000,
               year = 2021, month = 9, day = 26, hour = 10, min = 20, sec = 30),
    data.frame(setter = "day<-", start = "2019-01-31T10:20:30", value = -1000,
               year = 2016, month = 4, day = 5, hour = 10, min = 20, sec = 30),
    data.frame(setter = "mday<-", start = "2019-01-31T10:20:30", value = 70,
               year = 2019, month = 3, day = 11, hour = 10, min = 20, sec = 30),
    data.frame(setter = "hour<-", start = "2019-01-31T10:20:30", value = 24,
               year = 2019, month = 2, day = 1, hour = 0, min = 20, sec = 30),
    data.frame(setter = "hour<-", start = "2019-01-31T10:20:30", value = -1,
               year = 2019, month = 1, day = 30, hour = 23, min = 20, sec = 30),
    data.frame(setter = "hour<-", start = "2019-01-31T10:20:30", value = 70,
               year = 2019, month = 2, day = 2, hour = 22, min = 20, sec = 30),
    data.frame(setter = "hour<-", start = "2019-01-31T10:20:30", value = 1000,
               year = 2019, month = 3, day = 13, hour = 16, min = 20, sec = 30),
    data.frame(setter = "hour<-", start = "2019-01-31T10:20:30", value = -1000,
               year = 2018, month = 12, day = 20, hour = 8, min = 20, sec = 30),
    data.frame(setter = "minute<-", start = "2019-01-31T10:20:30", value = 60,
               year = 2019, month = 1, day = 31, hour = 11, min = 0, sec = 30),
    data.frame(setter = "minute<-", start = "2019-01-31T10:20:30", value = -1,
               year = 2019, month = 1, day = 31, hour = 9, min = 59, sec = 30),
    data.frame(setter = "minute<-", start = "2019-01-31T10:20:30", value = 1000,
               year = 2019, month = 2, day = 1, hour = 2, min = 40, sec = 30),
    data.frame(setter = "second<-", start = "2019-01-31T10:20:30", value = 60,
               year = 2019, month = 1, day = 31, hour = 10, min = 21, sec = 0),
    data.frame(setter = "second<-", start = "2019-01-31T10:20:30", value = -1,
               year = 2019, month = 1, day = 31, hour = 10, min = 19, sec = 59),
    data.frame(setter = "second<-", start = "2019-01-31T10:20:30", value = 61.5,
               year = 2019, month = 1, day = 31, hour = 10, min = 21, sec = 1.5),
    data.frame(setter = "second<-", start = "2019-12-31T23:59:30", value = 60,
               year = 2020, month = 1, day = 1, hour = 0, min = 0, sec = 0)
  )

  for (i in seq_len(nrow(cases))) {
    set <- assign_field(cases$setter[i], as.parttime(cases$start[i]), cases$value[i])
    expect_identical(
      datetime_fields(set),
      unname(as.matrix(cases[i, c("year", "month", "day", "hour", "min", "sec")])),
      info = paste(cases$setter[i], cases$value[i], "on", cases$start[i])
    )
  }
})

test_that("a replacement accessor carries over as lubridate's does on a POSIXct", {
  start <- "2019-01-15T10:20:30"
  at <- as.POSIXct("2019-01-15 10:20:30", tz = "UTC")
  values <- list(
    "year<-" = c(0, -1, 1900, 2020),
    "month<-" = c(0, 1, 12, 13, 70),
    "day<-" = c(0, -1, 13, 31, 32, 70, 1000, -1000),
    "hour<-" = c(0, -1, 23, 24, 70, 1000, -1000),
    "minute<-" = c(0, -1, 59, 60, 70, 1000, -1000),
    "second<-" = c(0, -1, 59, 60, 70, 1000, -1000)
  )

  for (setter in names(values)) {
    for (value in values[[setter]]) {
      theirs <- as.POSIXlt(getExportedValue("lubridate", setter)(at, value), tz = "UTC")
      expect_identical(
        datetime_fields(assign_field(setter, as.parttime(start), value)),
        cbind(theirs$year + 1900, theirs$mon + 1, theirs$mday, theirs$hour, theirs$min, theirs$sec),
        info = paste(setter, value)
      )
    }
  }
})

test_that("a replacement accessor agrees with assignment into the field matrix", {
  values <- rbind(
    data.frame(setter = "year<-", field = "year", value = c(0, -1, 2020, 1e9)),
    data.frame(setter = "month<-", field = "month", value = c(0, -1, 2, 13, 70, 1e9)),
    data.frame(setter = "day<-", field = "day", value = c(0, -1, 13, 32, 60, 70, 1e7, -1e7)),
    data.frame(setter = "hour<-", field = "hour", value = c(0, -1, 24, 70, 1e9, -1e9)),
    data.frame(setter = "minute<-", field = "min", value = c(0, -1, 60, 1000, 1e9, -1e9)),
    data.frame(setter = "second<-", field = "sec", value = c(0, -1, 60, 1000, 1e9, -1e9))
  )

  for (i in seq_len(nrow(values))) {
    by_matrix <- as.parttime("2019-01-31T10:20:30")
    by_matrix[, values$field[i]] <- values$value[i]
    expect_identical(
      datetime_fields(assign_field(values$setter[i], as.parttime("2019-01-31T10:20:30"), values$value[i])),
      datetime_fields(by_matrix),
      info = paste(values$setter[i], values$value[i])
    )
  }
})

test_that("a carry of any size is exact and agrees with lubridate", {
  start <- "2019-01-31T10:20:30"
  at <- as.POSIXct("2019-01-31 10:20:30", tz = "UTC")
  sizes <- c(1e6, 1e7, 1e9, 1e11, -1e6, -1e7, -1e9, -1e11)

  for (setter in c("day<-", "hour<-", "minute<-", "second<-")) {
    for (value in sizes) {
      theirs <- as.POSIXlt(getExportedValue("lubridate", setter)(at, value), tz = "UTC")
      expect_identical(
        datetime_fields(assign_field(setter, as.parttime(start), value)),
        cbind(theirs$year + 1900, theirs$mon + 1, theirs$mday, theirs$hour, theirs$min, theirs$sec),
        info = paste(setter, value)
      )
    }
  }

  # known answers, so that the carry does not rest on lubridate alone
  expect_identical(
    datetime_fields(assign_field("day<-", as.parttime(start), 1e6)),
    cbind(4756, 11, 27, 10, 20, 30)
  )
  expect_identical(
    datetime_fields(assign_field("day<-", as.parttime(start), 1e7)),
    cbind(29398, 1, 25, 10, 20, 30)
  )
  expect_identical(
    datetime_fields(assign_field("day<-", as.parttime(start), 1e9)),
    cbind(2739926, 1, 3, 10, 20, 30)
  )
  expect_identical(
    datetime_fields(assign_field("hour<-", as.parttime(start), 1e9)),
    cbind(116098, 7, 16, 16, 20, 30)
  )
  expect_identical(
    datetime_fields(assign_field("day<-", as.parttime(start), -1e9)),
    cbind(-2735889, 12, 29, 10, 20, 30)
  )
})

test_that("one huge value among many carries by itself", {
  x <- as.parttime(rep("2019-01-31T10:20:30", 1000))
  day(x) <- c(rep(31, 999), 1e9)

  expect_identical(
    datetime_fields(x),
    rbind(
      matrix(c(2019, 1, 31, 10, 20, 30), nrow = 999, ncol = 6, byrow = TRUE),
      c(2739926, 1, 3, 10, 20, 30)
    )
  )
})

test_that("a value too large to carry exactly is an error", {
  x <- as.parttime("2019-01-31T10:20:30")
  for (setter in c("year<-", "month<-", "day<-", "hour<-", "minute<-", "second<-")) {
    expect_error(assign_field(setter, x, 1e17), "too large to carry over exactly", info = setter)
    expect_error(assign_field(setter, x, -2.9e17), "too large to carry over exactly", info = setter)
  }

  # a day within the bound whose count of days is past it
  expect_error(day(x) <- 2^52, "too large to carry over exactly")
  expect_error(x[, "day"] <- 1e17, "too large to carry over exactly")

  # 4e15 days is within it: the result is that many days on from January
  day(x) <- 4e15
  fields <- datetime_fields(x)
  expect_identical(
    civil_to_days(fields[, 1], fields[, 2]) + fields[, 3] - 1,
    civil_to_days(2019, 1) + 4e15 - 1
  )
  expect_identical(fields[, 4:6], c(10, 20, 30))
})

test_that("an out-of-range value keeps the known fields below an unknown one", {
  expect_silent(
    x <- as.parttime(
      c("2003-12--T13:15:17", "2003-12-15T13:-:17", "2003---15", "--12-31", "-----T07:15"),
      format = parse_cdisc_datetime
    )
  )

  by_accessor <- x
  hour(by_accessor) <- 25
  by_matrix <- x
  by_matrix[, "hour"] <- 25

  # the day takes the carry where it is known; an unknown day absorbs it
  expected <- rbind(
    c(2003, 12, NA, 1, 15, 17),
    c(2003, 12, 16, 1, NA, 17),
    c(2003, NA, 16, 1, NA, NA),
    c(NA, 1, 1, 1, NA, NA),
    c(NA, NA, NA, 1, 15, NA)
  )
  expect_identical(datetime_fields(by_accessor), expected)
  expect_identical(datetime_fields(by_matrix), expected)

  # seconds carry into an unknown minute, which stays unknown and passes
  # nothing on to the hour
  second(x) <- 3700
  expect_identical(
    datetime_fields(x),
    rbind(
      c(2003, 12, NA, 14, 16, 40),
      c(2003, 12, 15, 13, NA, 40),
      c(2003, NA, 15, NA, NA, 40),
      c(NA, 12, 31, NA, NA, 40),
      c(NA, NA, NA, 8, 16, 40)
    )
  )
})

test_that("a day is carried into a known month only", {
  # an unknown month has no length to carry by
  x <- parttime(year = 2003, month = NA, day = 15, hour = 13)
  day(x) <- 31
  expect_identical(datetime_fields(x), cbind(2003, NA_real_, 31, 13, NA_real_, NA_real_))
  day(x) <- 32
  expect_identical(datetime_fields(x), cbind(2003, NA_real_, NA_real_, 13, NA_real_, NA_real_))

  # February of an unknown year may have 29 days; past that the day depends on
  # the year and the month does not
  x <- parttime(year = NA, month = 2, day = 1)
  day(x) <- 29
  expect_identical(datetime_fields(x)[, 2:3], c(2, 29))
  day(x) <- 30
  expect_identical(datetime_fields(x)[, 2:3], c(3, NA))

  x <- parttime(year = NA, month = 3, day = 1)
  day(x) <- 0
  expect_identical(datetime_fields(x)[, 2:3], c(2, NA))

  # the same in every year
  x <- parttime(year = NA, month = 12, day = 1)
  day(x) <- 32
  expect_identical(datetime_fields(x)[, 2:3], c(1, 1))
  x <- parttime(year = NA, month = 6, day = 1)
  day(x) <- -30
  expect_identical(datetime_fields(x)[, 2:3], c(5, 1))
})

test_that("a replacement accessor recycles one value and carries each element by itself", {
  x <- as.parttime(c("2019-01-31T10:20:30", "2020-02-28", "2019-06", NA))

  day(x) <- 30
  expect_identical(
    datetime_fields(x),
    rbind(
      c(2019, 1, 30, 10, 20, 30),
      c(2020, 3, 1, NA, NA, NA),
      c(2019, 6, 30, NA, NA, NA),
      c(NA, NA, 30, NA, NA, NA)
    )
  )

  month(x) <- c(1, 2, 13, 4)
  expect_identical(
    datetime_fields(x),
    rbind(
      c(2019, 1, 30, 10, 20, 30),
      c(2020, 2, 1, NA, NA, NA),
      c(2020, 1, 30, NA, NA, NA),
      c(NA, 4, 30, NA, NA, NA)
    )
  )
})

test_that("assigning NA makes that field unknown and changes no other", {
  setters <- rbind(
    data.frame(setter = "year<-", field = 1),
    data.frame(setter = "month<-", field = 2),
    data.frame(setter = "mday<-", field = 3),
    data.frame(setter = "day<-", field = 3),
    data.frame(setter = "hour<-", field = 4),
    data.frame(setter = "minute<-", field = 5),
    data.frame(setter = "second<-", field = 6)
  )
  # 29 February, so that an unknown year leaves the day of the month in doubt
  x <- as.parttime(c("2016-02-29T10:20:30", "2019-12-31T23:59:59"))

  for (i in seq_len(nrow(setters))) {
    expected <- datetime_fields(x)
    expected[, setters$field[i]] <- NA
    expect_identical(
      datetime_fields(assign_field(setters$setter[i], x, NA)), expected,
      info = setters$setter[i]
    )
    expect_identical(
      datetime_fields(assign_field(setters$setter[i], x, NA_real_)), expected,
      info = setters$setter[i]
    )
  }

  tz(x) <- NA
  expect_identical(unname(tz(x)), c(NA_real_, NA_real_))
  expect_identical(datetime_fields(x), datetime_fields(as.parttime(c("2016-02-29T10:20:30", "2019-12-31T23:59:59"))))
})

test_that("an in-range value leaves a known field below an unknown one alone", {
  # unknown minute with known seconds, and an unknown month with a known day
  x <- parttime(
    year = c(2003, 2003), month = c(12, NA), day = c(15, 15),
    hour = c(13, NA), min = c(NA, NA), sec = c(17, NA)
  )

  hour(x) <- 5
  expect_identical(
    datetime_fields(x),
    rbind(c(2003, 12, 15, 5, NA, 17), c(2003, NA, 15, 5, NA, NA))
  )

  year(x) <- 2004
  expect_identical(
    datetime_fields(x),
    rbind(c(2004, 12, 15, 5, NA, 17), c(2004, NA, 15, 5, NA, NA))
  )
})

test_that("a carry into an unknown year leaves it unknown", {
  x <- parttime(year = NA, month = 12, day = 31)
  day(x) <- 32
  expect_identical(datetime_fields(x), cbind(NA_real_, 1, 1, NA_real_, NA_real_, NA_real_))
})

test_that("a replacement accessor refuses a value that is not a number for its field", {
  x <- as.parttime(c("2019-01-31T10:20:30", "2019-06", "2020"))
  whole <- c("year<-", "month<-", "mday<-", "day<-", "hour<-", "minute<-")

  for (setter in whole) {
    expect_error(assign_field(setter, x, 1.5), "whole number", info = setter)
  }
  expect_identical(unname(second(assign_field("second<-", x, 1.5))), c(1.5, 1.5, 1.5))

  for (setter in c(whole, "second<-", "tz<-")) {
    expect_error(assign_field(setter, x, Inf), "finite or NA", info = setter)
    expect_error(assign_field(setter, x, NaN), "finite or NA", info = setter)
    expect_error(
      assign_field(setter, x, TRUE),
      "numeric \\(or `NA`\\), not logical",
      class = "parttime_invalid_field_type",
      info = setter
    )
    expect_error(
      assign_field(setter, x, Sys.Date()),
      "numeric \\(or `NA`\\), not Date",
      class = "parttime_invalid_field_type",
      info = setter
    )
    expect_error(assign_field(setter, x, 1:2), class = "vctrs_error_incompatible_size", info = setter)
    expect_error(assign_field(setter, x, numeric(0)), class = "vctrs_error_incompatible_size", info = setter)
  }
  for (setter in c(whole, "second<-")) {
    expect_error(
      assign_field(setter, x, "3"),
      "numeric \\(or `NA`\\), not character",
      class = "parttime_invalid_field_type",
      info = setter
    )
  }

  y <- as.parttime("2018-03")
  year(y) <- I(2019)
  expect_identical(unname(year(y)), 2019)
})

test_that("`tz<-` takes minutes, keeps the other fields and refuses a zone name", {
  x <- as.parttime(c("2019-01-31T10:20:30", "2019-06"))
  before <- datetime_fields(x)

  tz(x) <- c(330, -570)
  expect_identical(unname(tz(x)), c(330, -570))
  expect_identical(unname(vctrs::field(x, "pttm_mat")[, "tzhour"]), c(5.5, -9.5))
  expect_identical(datetime_fields(x), before)

  expect_error(tz(x) <- "America/New_York", "offset in minutes", class = "parttime_invalid_argument")
  expect_error(tz(x) <- "+0530", "offset in minutes", class = "parttime_invalid_argument")
})

test_that("`tz<-` takes a fraction of a minute and an offset of any size", {
  x <- as.parttime(c("2019-01-31T10:20:30", "2019-06"))
  before <- datetime_fields(x)

  tz(x) <- 30.5
  expect_identical(unname(tz(x)), c(30, 30))
  expect_identical(unname(vctrs::field(x, "pttm_mat")[, "tzhour"]), c(30.5, 30.5) / 60)
  expect_identical(datetime_fields(x), before)

  # the size is not checked: 100000 minutes is more than 69 days
  tz(x) <- c(100000, -100000)
  expect_identical(unname(tz(x)), c(100000, -100000))
  expect_identical(datetime_fields(x), before)
})

test_that("tz() returns exact whole minutes for fractional-hour offsets", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  x <- as.parttime(c(
    "2020-01-01T10:30+05:10",
    "2020-01-01T10:30-05:45",
    "2020-01-01T10:30-00:15",
    "2020-01-01T10:30+05:30",
    "2020-01-01T10:30+05:45"
  ))
  expect_identical(unname(tz(x)), c(310, -345, -15, 330, 345))
})

test_that("assigning NA via a replacement accessor clears tzhour when no date or time remains", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  x <- as.parttime("2019")
  year(x) <- NA
  expect_identical(is.na(x), TRUE)
  expect_identical(vctrs::vec_detect_missing(x), TRUE)
  expect_identical(unname(x[, "tzhour"]), NA_real_)
  expect_identical(fields_of(x), fields_of(as.parttime(NA_character_)))

  y <- as.parttime(c("2019", "2020-03"))
  year(y) <- NA
  expect_identical(is.na(y), c(TRUE, FALSE))
  expect_identical(vctrs::vec_detect_missing(y), c(TRUE, FALSE))
  expect_identical(unname(y[, "tzhour"]), c(NA_real_, 0))
})

test_that("the accessors pass other objects to lubridate, which they mask", {
  # parttime's generics mask lubridate's once parttime is attached after it,
  # so a Date or a POSIXct reaching them must still get lubridate's answer.
  d <- as.Date("2020-02-29")
  ct <- as.POSIXct("2021-03-04 05:06:07", tz = "America/New_York")

  expect_identical(parttime::year(d), 2020)
  expect_identical(parttime::month(d), 2)
  expect_identical(parttime::month(d, label = TRUE), lubridate::month(d, label = TRUE))
  expect_identical(parttime::mday(d), 29L)
  expect_identical(parttime::day(d), 29L)
  expect_identical(parttime::hour(ct), 5L)
  expect_identical(parttime::minute(ct), 6L)
  expect_identical(parttime::second(ct), 7)
  expect_identical(parttime::tz(ct), "America/New_York")

  mday_set <- d
  mday_set <- parttime::`mday<-`(mday_set, value = 3)
  expect_identical(mday_set, as.Date("2020-02-03"))
  expect_identical(parttime::`year<-`(d, value = 2024), as.Date("2024-02-29"))
  expect_identical(parttime::`month<-`(d, value = 1), as.Date("2020-01-29"))
  at <- function(text) as.POSIXct(text, tz = "America/New_York")
  expect_identical(parttime::`hour<-`(ct, value = 9), at("2021-03-04 09:06:07"))
  expect_identical(parttime::`minute<-`(ct, value = 30), at("2021-03-04 05:30:07"))
  expect_identical(parttime::`second<-`(ct, value = 45), at("2021-03-04 05:06:45"))

  tz_set <- parttime::`tz<-`(ct, value = "UTC")
  expect_identical(tz_set, as.POSIXct("2021-03-04 05:06:07", tz = "UTC"))
})
