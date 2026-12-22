test_that("a partial time includes one that agrees on every field it knows", {
  cases <- rbind(
    data.frame(e1 = "2019", e2 = "2019", includes = TRUE),
    data.frame(e1 = "2019", e2 = "2019-03", includes = TRUE),
    data.frame(e1 = "2019", e2 = "2019-03-01T10:30:15", includes = TRUE),
    data.frame(e1 = "2019-03", e2 = "2019-03-01", includes = TRUE),
    data.frame(e1 = "2019-03-01", e2 = "2019-03", includes = FALSE),
    data.frame(e1 = "2019-03", e2 = "2019", includes = FALSE),
    data.frame(e1 = "2018", e2 = "2016-05", includes = FALSE),
    data.frame(e1 = "2019-03", e2 = "2019-04-01", includes = FALSE),
    data.frame(e1 = "2019-03-01T10:30:15", e2 = "2019-03-01T10:30:15", includes = TRUE),
    data.frame(e1 = "2019-03-01T10:30:15", e2 = "2019-03-01T10:30:16", includes = FALSE)
  )

  expect_identical(
    includes(as.parttime(cases$e1), as.parttime(cases$e2)),
    cases$includes
  )
})

test_that("a value with an unknown field in the middle includes by its known fields", {
  expect_warning(
    day_15 <- as.parttime("2019---15", format = parse_cdisc_datetime),
    "experimental"
  )
  expect_identical(
    includes(day_15, as.parttime(c("2019-03-15", "2019-03-16", "2019-03-15T10:00", "2019-03"))),
    c(TRUE, FALSE, TRUE, FALSE)
  )
})

test_that("values at different UTC offsets do not include one another", {
  expect_identical(
    includes(
      as.parttime("2019-03-01T10:00:00+02:00"),
      as.parttime(c("2019-03-01T10:00:00+02:00", "2019-03-01T08:00:00+00:00"))
    ),
    c(TRUE, FALSE)
  )
})

test_that("a missing partial time includes everything and is included in nothing else", {
  missing <- as.parttime(NA)
  known <- as.parttime("2018")

  expect_identical(includes(missing, known), TRUE)
  expect_identical(includes(known, missing), FALSE)
  expect_identical(includes(missing, missing), TRUE)
  expect_identical(
    includes(as.parttime(c(NA, "2018", NA)), as.parttime(c("2018", NA, NA))),
    c(TRUE, FALSE, TRUE)
  )
})

test_that("includes() reads a character, a Date and a date-time as a partial time", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  x <- as.parttime(c("2019", "2019-03-01", "2019-03-02"))

  expect_identical(includes(x, "2019-03"), c(TRUE, FALSE, FALSE))
  expect_identical(includes(x, c("2019-03", "2019-03-01", "2019-03-02T10:00")), c(TRUE, TRUE, TRUE))
  expect_identical(includes(x, as.Date("2019-03-01")), c(TRUE, TRUE, FALSE))
  expect_identical(
    includes(x, as.POSIXct("2019-03-01 10:00:00", tz = "UTC")),
    c(TRUE, TRUE, FALSE)
  )
  expect_identical(
    includes(x, as.POSIXlt("2019-03-01 10:00:00", tz = "UTC")),
    c(TRUE, TRUE, FALSE)
  )
  expect_identical(includes(x, NA), c(FALSE, FALSE, FALSE))
})

test_that("includes() recycles a side of length one and refuses other lengths", {
  x <- as.parttime(c("2019", "2021"))

  expect_identical(includes(x, as.parttime("2019-03")), c(TRUE, FALSE))
  expect_identical(includes(as.parttime("2019"), as.parttime(c("2019-03", "2021-03"))), c(TRUE, FALSE))
  expect_identical(includes(as.parttime("2019"), as.parttime("2019-03")), TRUE)
  expect_identical(includes(as.parttime(character(0)), as.parttime(character(0))), logical(0))
  expect_identical(includes(as.parttime(character(0)), "2019"), logical(0))
  expect_error(
    includes(x, as.parttime(c("2019", "2020", "2021"))),
    "Can't recycle `e1` (size 2) to match `e2` (size 3)",
    fixed = TRUE,
    class = "vctrs_error_incompatible_size"
  )
})

test_that("includes() stops for a type with no reading as a partial time", {
  x <- as.parttime(c("2019", "2021"))
  ts <- as.timespan(x)

  expect_error(
    includes(x, 2019),
    "'includes' is not defined for \"partial_time\" and \"numeric\" objects",
    fixed = TRUE
  )
  expect_error(
    includes(x, ts),
    "'includes' is not defined for \"partial_time\" and \"timespan\" objects",
    fixed = TRUE
  )
  expect_error(
    includes(ts, 2019),
    "'includes' is not defined for \"timespan\" and \"numeric\" objects",
    fixed = TRUE
  )
  expect_error(
    includes(ts, factor("2019")),
    "'includes' is not defined for \"timespan\" and \"factor\" objects",
    fixed = TRUE
  )
})

test_that("a timespan includes the partial times that lie within it", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  year <- as.timespan(as.parttime("2019"))
  cases <- rbind(
    data.frame(e2 = "2019", includes = TRUE),
    data.frame(e2 = "2019-03", includes = TRUE),
    data.frame(e2 = "2019-01-01T00:00:00", includes = TRUE),
    data.frame(e2 = "2019-12-31T23:59:59", includes = TRUE),
    data.frame(e2 = "2019-12-31T23:59:59.500", includes = TRUE),
    data.frame(e2 = "2020-01-01T00:00:00", includes = FALSE),
    data.frame(e2 = "2018-12-31T23:59:59", includes = FALSE),
    data.frame(e2 = "2018", includes = FALSE),
    data.frame(e2 = "2020", includes = FALSE),
    # 23:00 UTC on the last day of 2018
    data.frame(e2 = "2019-01-01T01:00:00+02:00", includes = FALSE),
    # 01:00 UTC on the first day of 2019
    data.frame(e2 = "2018-12-31T23:00:00-02:00", includes = TRUE)
  )

  expect_identical(includes(year, as.parttime(cases$e2)), cases$includes)
  expect_identical(includes(year, cases$e2), cases$includes)
})

test_that("a timespan includes a Date and a date-time that lie within it", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  year <- as.timespan(as.parttime("2019"))

  expect_identical(includes(year, as.Date(c("2019-03-01", "2020-01-01"))), c(TRUE, FALSE))
  expect_identical(
    includes(year, as.POSIXct(c("2019-03-01 10:00:00", "2020-01-01 00:00:00"), tz = "UTC")),
    c(TRUE, FALSE)
  )
})

test_that("a value in the last part of a timespan is included only if it ends within it", {
  spring <- timespan("2019-03", "2019-06")

  expect_identical(
    includes(spring, c("2019-04-15", "2019-05-31", "2019-05", "2019-06-01", "2019-06", "2019")),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  )
})

test_that("a timespan includes the timespans that lie within it", {
  spring <- timespan("2019-03", "2019-06")

  expect_identical(
    includes(
      spring,
      timespan(
        c("2019-04", "2019-04", "2019-02", "2019-03"),
        c("2019-05", "2019-07", "2019-05", "2019-06")
      )
    ),
    c(TRUE, FALSE, FALSE, TRUE)
  )
})

test_that("a bound is included by its own kind, and an excluded bound includes no included one", {
  closed <- timespan("2019-01-01T00:00:00", "2020-01-01T00:00:00", inclusive = c(TRUE, TRUE))
  open <- timespan("2019-01-01T00:00:00", "2020-01-01T00:00:00", inclusive = c(FALSE, FALSE))
  times <- as.parttime(c(
    "2019-01-01T00:00:00",
    "2019-01-01T00:00:01",
    "2019-12-31T23:59:59",
    "2020-01-01T00:00:00",
    "2020-01-01T00:00:01"
  ))

  expect_identical(includes(closed, times), c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(includes(open, times), c(FALSE, TRUE, TRUE, FALSE, FALSE))

  expect_identical(includes(closed, closed), TRUE)
  expect_identical(includes(closed, open), TRUE)
  expect_identical(includes(open, open), TRUE)
  expect_identical(includes(open, closed), FALSE)
})

test_that("a value with an unknown UTC offset is included only if every reading is", {
  withr::local_options(parttime.assume_tz_offset = NA)
  utc_day <- timespan("2019-03-02T00:00:00+00:00", "2019-03-03T00:00:00+00:00")

  # 10:00 on the 2nd at an unknown offset is between 20:00 on the 1st and
  # 22:00 on the 2nd in UTC
  expect_identical(includes(utc_day, as.parttime("2019-03-02T10:00:00")), FALSE)
  expect_identical(includes(utc_day, as.parttime("2019-03-02T10:00:00+00:00")), TRUE)

  # a day at an unknown offset can be any time from 10:00 UTC the day before
  # to 12:00 UTC the day after
  unknown_day <- as.timespan(as.parttime("2019-03-02"))
  expect_identical(
    includes(
      unknown_day,
      as.parttime(c(
        "2019-03-01T09:59:59+00:00",
        "2019-03-01T10:00:00+00:00",
        "2019-03-03T11:59:59+00:00",
        "2019-03-03T12:00:00+00:00"
      ))
    ),
    c(FALSE, TRUE, TRUE, FALSE)
  )
})

test_that("a bound with no known field is open-ended", {
  from_2019 <- timespan("2019", NA)
  until_2021 <- timespan(NA, "2021")

  expect_identical(
    includes(from_2019, as.parttime(c("2018", "2019", "9999", NA))),
    c(FALSE, TRUE, TRUE, FALSE)
  )
  expect_identical(
    includes(until_2021, as.parttime(c("2018", "2020-12-31T23:59:59", "2021", NA))),
    c(TRUE, TRUE, FALSE, FALSE)
  )
  expect_identical(
    includes(from_2019, timespan(c("2020", "2018", "2020"), c(NA, NA, "2021"))),
    c(TRUE, FALSE, TRUE)
  )
  expect_identical(includes(timespan("2019", "2021"), timespan("2020", NA)), FALSE)
})

test_that("a missing timespan includes everything and is included in nothing else", {
  missing <- as.timespan(as.parttime(NA))
  year <- as.timespan(as.parttime("2019"))

  expect_identical(includes(missing, year), TRUE)
  expect_identical(includes(missing, as.parttime(c("2019", NA))), c(TRUE, TRUE))
  expect_identical(includes(missing, missing), TRUE)
  expect_identical(includes(year, missing), FALSE)
  expect_identical(includes(year, as.parttime(NA)), FALSE)
  expect_identical(includes(year, NA), FALSE)
})

test_that("includes() on timespans recycles a side of length one and refuses other lengths", {
  years <- as.timespan(as.parttime(c("2019", "2021")))

  expect_identical(includes(years, as.parttime("2019-03")), c(TRUE, FALSE))
  expect_identical(includes(years[1], as.parttime(c("2019-03", "2021-03"))), c(TRUE, FALSE))
  expect_identical(includes(years[0], as.parttime(character(0))), logical(0))
  expect_identical(includes(years[0], years[0]), logical(0))
  expect_error(
    includes(years, as.parttime(c("2019", "2020", "2021"))),
    class = "vctrs_error_incompatible_size"
  )
})

test_that("an unknown year is unbounded in includes(), as in a comparison", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # a start whose year is unknown reaches before year 0
  from_march <- timespan(parttime(NA, 3, 1), "2020")
  expect_identical(includes(from_march, as.parttime("-0044-03-15")), TRUE)
  expect_identical(includes(from_march, as.parttime("2021")), FALSE)
  # a value whose year is unknown reaches past 9999, so only an open end holds it
  expect_identical(includes(timespan("2000", "9999"), parttime(NA, 3, 1)), FALSE)
  expect_identical(includes(timespan(NA, NA), parttime(NA, 3, 1)), TRUE)
  expect_identical(includes(timespan(parttime(NA, 1, 1), NA), parttime(NA, 3, 1)), TRUE)
  # an explicit end in 9999 is a bound
  expect_identical(includes(timespan(NA, "9999"), parttime(10001)), FALSE)
  expect_identical(includes(timespan(NA, "9999"), parttime(9998)), TRUE)
  # and agrees with `<`
  expect_identical(as.logical(as.timespan("-0044-03-15") < from_march), NA)
})

test_that("a timespan that is not missing does not include a missing value", {
  open_from_march <- timespan(parttime(NA, 3, 1), NA)
  expect_identical(includes(open_from_march, parttime(NA)), FALSE)
  expect_identical(includes(open_from_march, as.timespan(NA)), FALSE)
  # timespan(NA, NA) is itself missing
  expect_identical(includes(timespan(NA, NA), as.timespan(NA)), TRUE)
  expect_identical(includes(as.timespan(NA), open_from_march), TRUE)
  # 1 March of an unknown year is not missing: each of its times, 1 March of
  # any year, is after some 1 March and before an open end
  expect_identical(includes(open_from_march, as.timespan(parttime(NA, 3, 1))), TRUE)
})
