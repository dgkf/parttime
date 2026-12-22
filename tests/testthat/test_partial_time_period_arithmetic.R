# the date and time fields of `x`, without the offset or the row names
period_test_fields <- function(x) {
  unname(vctrs::field(x, "pttm_mat")[, c("year", "month", "day", "hour", "min", "sec"), drop = FALSE])
}

# the same fields of a POSIXct read at UTC
posixct_fields <- function(x) {
  lt <- as.POSIXlt(x, tz = "UTC")
  cbind(lt$year + 1900, lt$mon + 1, lt$mday, lt$hour, lt$min, lt$sec)
}

test_that("a period is added and subtracted in every order of the arguments", {
  x <- as.parttime(c("2019-12-31T23:30:15", "2016-02-28T00:00:00"))
  per <- lubridate::days(1) + lubridate::minutes(45)

  expected <- rbind(c(2020, 1, 2, 0, 15, 15), c(2016, 2, 29, 0, 45, 0))
  expect_s3_class(x + per, "partial_time")
  expect_identical(period_test_fields(x + per), expected)
  expect_identical(period_test_fields(per + x), expected)

  expect_s3_class(x - per, "partial_time")
  expect_identical(
    period_test_fields(x - per),
    rbind(c(2019, 12, 30, 22, 45, 15), c(2016, 2, 26, 23, 15, 0))
  )
  expect_identical(period_test_fields(x + per - per), period_test_fields(x))

  expect_error(per - x, "Incompatible classes")
})

test_that("adding days, hours, minutes and seconds agrees with POSIXct arithmetic", {
  starts <- c(
    "2019-01-02T03:04:05", "2019-01-31T23:59:59", "2019-12-31T23:59:59",
    "2016-02-28T12:00:00", "2016-02-29T00:00:00", "2015-03-01T00:00:00",
    "1900-02-28T23:00:00", "2000-02-28T23:00:00"
  )
  x <- as.parttime(starts)
  at <- as.POSIXct(starts, tz = "UTC", format = "%Y-%m-%dT%H:%M:%S")
  periods <- list(
    lubridate::days(1), lubridate::days(27), lubridate::days(28), lubridate::days(31),
    lubridate::days(90), lubridate::days(366), lubridate::days(10000),
    lubridate::hours(1), lubridate::hours(24), lubridate::hours(1000),
    lubridate::minutes(1), lubridate::minutes(100000),
    lubridate::seconds(1), lubridate::seconds(0.5), lubridate::seconds(10000000),
    lubridate::days(40) + lubridate::hours(30) + lubridate::minutes(90) + lubridate::seconds(75.25)
  )

  for (per in periods) {
    seconds <- lubridate::period_to_seconds(per)
    expect_identical(period_test_fields(x + per), posixct_fields(at + seconds), info = format(per))
    expect_identical(period_test_fields(per + x), posixct_fields(at + seconds), info = format(per))
    expect_identical(period_test_fields(x - per), posixct_fields(at - seconds), info = format(per))
  }
})

test_that("adding months and years agrees with lubridate where the day exists", {
  starts <- c("2019-01-15T10:20:30", "2016-02-28T23:59:59", "2019-12-01T00:00:00")
  x <- as.parttime(starts)
  at <- as.POSIXct(starts, tz = "UTC", format = "%Y-%m-%dT%H:%M:%S")
  periods <- list(
    lubridate::period(month = 1), lubridate::period(month = 11), lubridate::period(month = 12),
    lubridate::period(month = 1000), lubridate::years(1), lubridate::years(100),
    lubridate::years(1) + lubridate::period(month = 14) + lubridate::days(3) + lubridate::hours(30)
  )

  for (per in periods) {
    expect_identical(period_test_fields(x + per), posixct_fields(at + per), info = format(per))
    expect_identical(period_test_fields(x - per), posixct_fields(at - per), info = format(per))
  }
})

test_that("a day past the end of its month counts on into the next", {
  cases <- rbind(
    data.frame(start = "2019-01-31", months = 1, year = 2019, month = 3, day = 3),
    data.frame(start = "2020-01-31", months = 1, year = 2020, month = 3, day = 2),
    data.frame(start = "2019-03-31", months = 1, year = 2019, month = 5, day = 1),
    data.frame(start = "2019-03-31", months = -1, year = 2019, month = 3, day = 3),
    data.frame(start = "2016-02-29", months = 12, year = 2017, month = 3, day = 1),
    data.frame(start = "2016-02-29", months = 48, year = 2020, month = 2, day = 29)
  )

  for (i in seq_len(nrow(cases))) {
    sum <- as.parttime(cases$start[i]) + lubridate::period(month = cases$months[i])
    expect_identical(
      period_test_fields(sum)[, 1:3],
      unname(unlist(cases[i, c("year", "month", "day")])),
      info = paste(cases$start[i], cases$months[i])
    )
  }
})

test_that("an unknown field stays unknown and nothing is carried out of it", {
  cases <- list(
    list(start = "2019", per = lubridate::period(month = 1), fields = c(2019, NA, NA, NA, NA, NA)),
    list(start = "2019", per = lubridate::period(month = 18), fields = c(2019, NA, NA, NA, NA, NA)),
    list(start = "2019", per = lubridate::years(2), fields = c(2021, NA, NA, NA, NA, NA)),
    list(start = "2019-06", per = lubridate::days(40), fields = c(2019, 6, NA, NA, NA, NA)),
    list(start = "2019-06", per = lubridate::period(month = 7), fields = c(2020, 1, NA, NA, NA, NA)),
    list(start = "2019-06-30", per = lubridate::hours(30), fields = c(2019, 6, 30, NA, NA, NA)),
    list(start = "2019-06-30", per = lubridate::days(1), fields = c(2019, 7, 1, NA, NA, NA)),
    list(start = "2019-06-30T23", per = lubridate::minutes(90), fields = c(2019, 6, 30, 23, NA, NA)),
    list(start = "2019-06-30T23", per = lubridate::hours(1), fields = c(2019, 7, 1, 0, NA, NA)),
    list(start = "2019-06-30T23:59", per = lubridate::seconds(3600), fields = c(2019, 6, 30, 23, 59, NA)),
    list(start = "2019-06-30T23:59", per = lubridate::minutes(1), fields = c(2019, 7, 1, 0, 0, NA))
  )

  for (case in cases) {
    expect_identical(
      period_test_fields(as.parttime(case$start) + case$per),
      rbind(as.numeric(case$fields)),
      info = paste(case$start, format(case$per))
    )
  }
})

test_that("a sum within range leaves a known field below an unknown one alone", {
  # a known day of an unknown month, and known seconds of an unknown minute
  x <- parttime(
    year = c(2003, 2003), month = c(NA, 12), day = c(15, 15),
    hour = c(13, 13), min = c(NA, NA), sec = c(NA, 17)
  )

  expect_identical(
    period_test_fields(x + lubridate::hours(1) + lubridate::days(2)),
    rbind(c(2003, NA, 17, 14, NA, NA), c(2003, 12, 17, 14, NA, 17))
  )
})

test_that("adding a period keeps the UTC offset", {
  x <- as.parttime(c("2019-01-01T10:00:00+05:30", "2019-01-01T23:00:00-09:00"))
  sum <- x + lubridate::hours(2)

  expect_identical(unname(tz(sum)), c(330, -540))
  expect_identical(
    period_test_fields(sum),
    rbind(c(2019, 1, 1, 12, 0, 0), c(2019, 1, 2, 1, 0, 0))
  )
})

test_that("the value and the period are recycled to a common length", {
  x <- as.parttime(c("2019-01-30", "2019-02-27", "2019-12-30"))
  days <- lubridate::days(1:3)

  expect_identical(
    period_test_fields(x + days)[, 1:3],
    rbind(c(2019, 1, 31), c(2019, 3, 1), c(2020, 1, 2))
  )
  expect_identical(
    period_test_fields(x[1] + days)[, 1:3],
    rbind(c(2019, 1, 31), c(2019, 2, 1), c(2019, 2, 2))
  )
  expect_identical(
    period_test_fields(days + x[1])[, 1:3],
    rbind(c(2019, 1, 31), c(2019, 2, 1), c(2019, 2, 2))
  )
  expect_identical(
    period_test_fields(x + days[2])[, 1:3],
    rbind(c(2019, 2, 1), c(2019, 3, 1), c(2020, 1, 1))
  )
  expect_identical(
    period_test_fields(x - days)[, 1:3],
    rbind(c(2019, 1, 29), c(2019, 2, 25), c(2019, 12, 27))
  )

  expect_error(x + lubridate::days(1:2), class = "vctrs_error_incompatible_size")
  expect_error(lubridate::days(1:2) + x, class = "vctrs_error_incompatible_size")
  expect_error(x - lubridate::days(1:2), class = "vctrs_error_incompatible_size")
  expect_error(x + lubridate::days(numeric(0)), class = "vctrs_error_incompatible_size")
})

test_that("an empty value or period gives an empty value", {
  empty <- as.parttime(character(0))

  expect_s3_class(empty + lubridate::days(1), "partial_time")
  expect_identical(length(empty + lubridate::days(1)), 0L)
  expect_identical(length(lubridate::days(1) + empty), 0L)
  expect_identical(length(empty - lubridate::days(1)), 0L)
  expect_identical(length(empty + lubridate::days(numeric(0))), 0L)
  expect_identical(length(as.parttime("2019") + lubridate::days(numeric(0))), 0L)
})

test_that("a missing period or a missing value gives a missing value", {
  x <- as.parttime(c("2019-01-30T10:00:00", "2019-02-27T10:00:00", NA))
  days <- lubridate::days(c(1, NA, 1))

  for (sum in list(x + days, days + x, x - days)) {
    expect_identical(is.na(sum), c(FALSE, TRUE, TRUE))
    expect_identical(period_test_fields(sum)[2:3, ], matrix(NA_real_, 2, 6))
    # wholly missing, offset included, as any other missing value is
    expect_identical(unname(vctrs::field(sum, "pttm_mat")[2:3, "tzhour"]), c(NA_real_, NA_real_))
    expect_identical(vctrs::vec_detect_missing(sum), c(FALSE, TRUE, TRUE))
  }
  expect_identical(period_test_fields(x + days)[1, ], c(2019, 1, 31, 10, 0, 0))

  expect_identical(is.na(as.parttime("2019-01-30") + lubridate::days(NA)), TRUE)
  expect_identical(is.na(as.parttime(NA) + lubridate::days(1)), TRUE)
})

test_that("an infinite period is refused", {
  x <- as.parttime("2019-01-30T10:00:00")
  expect_error(x + lubridate::days(Inf), "must be finite")
  expect_error(lubridate::seconds(-Inf) + x, "must be finite")
  expect_error(x - lubridate::hours(Inf), "must be finite")
})

test_that("a period of any size is added exactly, as lubridate adds it to a POSIXct", {
  starts <- c("2019-01-31T10:20:30", "2016-02-29T23:59:59", "0000-03-01T00:00:00")
  x <- as.parttime(starts)
  at <- lubridate::make_datetime(c(2019, 2016, 0), c(1, 2, 3), c(31, 29, 1), c(10, 23, 0), c(20, 59, 0), c(30, 59, 0))
  # lubridate adds days, hours and minutes as 32-bit integers, so they stay
  # below 2^31 here; its seconds are not limited that way
  periods <- list(
    lubridate::days(1e6), lubridate::days(1e7), lubridate::days(1e9),
    lubridate::hours(1e9), lubridate::minutes(2e9), lubridate::seconds(1e12)
  )

  for (per in periods) {
    expect_identical(period_test_fields(x + per), posixct_fields(at + per), info = format(per))
    expect_identical(period_test_fields(per + x), posixct_fields(at + per), info = format(per))
    expect_identical(period_test_fields(x - per), posixct_fields(at - per), info = format(per))
    expect_identical(period_test_fields(x + per - per), period_test_fields(x), info = format(per))
  }

  # past what lubridate adds: a known answer
  expect_identical(
    period_test_fields(x[1] + lubridate::minutes(1e11)),
    cbind(192151, 7, 7, 21, 0, 30)
  )

  expect_error(x + lubridate::days(1e17), "too large to carry over exactly")
  expect_error(x - lubridate::hours(2.9e17), "too large to carry over exactly")
})

test_that("a sum out of range keeps the known fields below an unknown one", {
  expect_warning(
    x <- as.parttime(
      c("2003-12--T10:15:17", "2003-12-15T13:-:17", "-----T07:15", "--12-31T23:15", "2003---15T01:30"),
      format = parse_cdisc_datetime
    ),
    "experimental"
  )

  # 30 hours past 10:00 of an unknown day is 16:00 of an unknown day
  expect_identical(
    period_test_fields(x + lubridate::hours(30)),
    rbind(
      c(2003, 12, NA, 16, 15, 17),
      c(2003, 12, 16, 19, NA, 17),
      c(NA, NA, NA, 13, 15, NA),
      c(NA, 1, 2, 5, 15, NA),
      c(2003, NA, 16, 7, 30, NA)
    )
  )
  expect_identical(
    period_test_fields(x - lubridate::minutes(90) - lubridate::seconds(20)),
    rbind(
      c(2003, 12, NA, 8, 44, 57),
      c(2003, 12, 15, 13, NA, 57),
      c(NA, NA, NA, 5, 45, NA),
      c(NA, 12, 31, 21, 45, NA),
      c(2003, NA, 15, 0, 0, NA)
    )
  )
})
