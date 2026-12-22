# Instants are compared as text in UTC so that each expected value is one a
# reader can check by subtracting the offset from the recorded time.
in_utc <- function(x) format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC")

test_that("as.POSIXct() subtracts an offset of either sign", {
  cases <- c(
    "2024-03-10T08:00:00-04:00" = "2024-03-10 12:00:00",
    "2024-03-10T08:00:00-05:30" = "2024-03-10 13:30:00",
    "2024-03-10T08:00:00-03:30" = "2024-03-10 11:30:00",
    "2024-03-10T08:00:00-00:30" = "2024-03-10 08:30:00",
    "2024-03-10T08:00:00-12:00" = "2024-03-10 20:00:00",
    "2024-03-10T08:00:00+05:30" = "2024-03-10 02:30:00",
    "2024-03-10T08:00:00+05:45" = "2024-03-10 02:15:00",  # Nepal
    "2024-03-10T08:00:00+14:00" = "2024-03-09 18:00:00",
    "2024-03-10T08:00:00+00:00" = "2024-03-10 08:00:00",
    "2024-03-10T08:00:00Z"      = "2024-03-10 08:00:00",
    "2024-03-10T22:00:00-04:00" = "2024-03-11 02:00:00"   # into the next day
  )
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(in_utc(as.POSIXct(as.parttime(names(cases)))), unname(cases))
    # one at a time, so that no value owes its answer to its neighbours
    for (i in seq_along(cases)) {
      expect_equal(in_utc(as.POSIXct(as.parttime(names(cases)[i]))), cases[[i]])
    }
  })
})

test_that("as.POSIXct() converts a vector mixing offsets and missing values", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c(
      "2024-03-10T08:00:00-04:00", NA, "2024-03-10T08:00:00+05:30",
      "2024-03-10T08:00:00", "2024-03-10T08:00:00-03:30"
    ))
    expect_equal(
      in_utc(as.POSIXct(x)),
      c("2024-03-10 12:00:00", NA, "2024-03-10 02:30:00",
        "2024-03-10 08:00:00", "2024-03-10 11:30:00")
    )
  })
})

test_that("a value with no offset has no instant", {
  # `parttime.assume_tz_offset = NA` asks that no offset be assumed, so the
  # value that states none is not placed on the UTC clock either.
  withr::with_options(list(parttime.assume_tz_offset = NA), {
    x <- as.parttime(c(
      "2024-03-10T08:00:00", "2024-03-10T08:00:00-04:00",
      "2024-03-10T08:00:00+05:30", "2024-03-10T08:00:00Z"
    ))
    expect_equal(unname(is.na(x[, "tzhour"])), c(TRUE, FALSE, FALSE, FALSE))
    expect_equal(
      in_utc(as.POSIXct(x, warn = FALSE)),
      c(NA, "2024-03-10 12:00:00", "2024-03-10 02:30:00", "2024-03-10 08:00:00")
    )
    expect_equal(
      in_utc(as.POSIXlt(x, warn = FALSE)),
      c(NA, "2024-03-10 12:00:00", "2024-03-10 02:30:00", "2024-03-10 08:00:00")
    )
    expect_equal(as.Date(x, warn = FALSE), as.Date(c(NA, rep("2024-03-10", 3))))
    expect_identical(
      as.double(x, warn = FALSE),
      1710028800 + c(NA, 12 * 3600, 2.5 * 3600, 8 * 3600)
    )
  })

  # an offset left out when the value is built is missing whatever the option
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- parttime(2024, 3, 10, 8, 0, 0, tzhour = c(NA, -4))
    expect_equal(in_utc(as.POSIXct(x, warn = FALSE)), c(NA, "2024-03-10 12:00:00"))
  })
})

test_that("as.POSIXlt(), as.Date() and as.double() share the conversion", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c(
      "2024-03-10T08:00:00-04:00", "2024-03-10T08:00:00-05:30",
      "2024-03-10T08:00:00+05:45", "2024-03-10T08:00:00Z", NA
    ))
    expect_equal(
      in_utc(as.POSIXlt(x)),
      c("2024-03-10 12:00:00", "2024-03-10 13:30:00", "2024-03-10 02:15:00",
        "2024-03-10 08:00:00", NA)
    )
    expect_equal(as.Date(x), as.Date(c(rep("2024-03-10", 4), NA)))
    # 2024-03-10 is 19792 days after 1970-01-01, so midnight UTC is 1710028800.
    expect_identical(
      as.double(x),
      1710028800 + c(12 * 3600, 13.5 * 3600, 2.25 * 3600, 8 * 3600, NA)
    )
  })
})

test_that("`tz` chooses the clock the instant is shown on, not the instant", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2024-03-10T08:00:00-04:00", "2024-03-10T08:00:00+05:30"))
    out <- as.POSIXct(x, tz = "America/New_York")
    expect_equal(attr(out, "tzone"), "America/New_York")
    expect_equal(in_utc(out), c("2024-03-10 12:00:00", "2024-03-10 02:30:00"))
  })
})

test_that("as.Date() gives the date of the instant on the clock of `tz`", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    # 22:00 at -04:00 is 02:00 UTC the next day; 02:00 at +05:30 is 20:30 UTC
    # the day before.
    x <- as.parttime(c("2024-03-10T22:00-04:00", "2024-03-10T02:00+05:30"))
    expect_equal(as.Date(x), as.Date(c("2024-03-11", "2024-03-09")))
    expect_equal(as.Date(x[1]), as.Date("2024-03-11"))
    expect_equal(as.Date(x[2]), as.Date("2024-03-09"))

    # New York is at -04:00 from 02:00 that morning and at -05:00 before it, so
    # the first is 22:00 on the 10th there and the second 15:30 on the 9th.
    expect_equal(
      as.Date(x, tz = "America/New_York"),
      as.Date(c("2024-03-10", "2024-03-09"))
    )
    # India is at +05:30 all year: 07:30 on the 11th and 02:00 on the 10th.
    expect_equal(
      as.Date(x, tz = "Asia/Kolkata"),
      as.Date(c("2024-03-11", "2024-03-10"))
    )
  })
})

test_that("a value with no day still has no instant", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(
      in_utc(as.POSIXct(as.parttime(c("2024", "2024-03", NA)), warn = FALSE)),
      rep(NA_character_, 3)
    )
  })
})

test_that("a fractional second stays in its own second", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c(
      "2024-03-10T08:00:00.250-04:00", "2024-03-10T08:00:00.700-04:00",
      "2024-03-10T08:00:59.700+05:30", "2024-03-10T08:00:00.500Z",
      "2024-03-10T23:59:59.900-03:30"
    ))
    expect_equal(
      in_utc(as.POSIXct(x)),
      c("2024-03-10 12:00:00", "2024-03-10 12:00:00", "2024-03-10 02:30:59",
        "2024-03-10 08:00:00", "2024-03-11 03:29:59")
    )
    # Seconds after 2024-03-10T00:00:00Z, so that the tolerance is far below a
    # second rather than relative to the 1.7e9 of the epoch.
    expect_equal(
      as.double(x) - 1710028800,
      c(43200.25, 43200.7, 9059.7, 28800.5, 86400 + 12599.9),
      tolerance = 1e-9
    )
  })
})

test_that("a second keeps its whole fraction, with no rounding", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2024-03-10T08:00:59.9996Z", "2024-03-10T08:00:59.9994Z"))
    # a double near 1.7e9 seconds holds about 0.2 microseconds
    expect_equal(
      as.double(x) - 1710028800,
      c(8 * 3600 + 59.9996, 8 * 3600 + 59.9994),
      tolerance = 1e-6 / (8 * 3600)
    )
    expect_identical(format(as.POSIXct(x), "%H:%M:%S", tz = "UTC"), c("08:00:59", "08:00:59"))
  })
})

test_that("a year outside 0 to 9999 converts to its instant", {
  x <- parttime(
    year = c(-44, 0, 10000, 2020), month = 3, day = 15,
    hour = 1, min = 2, sec = 3, tzhour = c(0, 0, 0, 5.5)
  )
  expected <- c(
    # days from 1970-01-01, from lubridate's proleptic Gregorian calendar
    as.numeric(lubridate::make_date(-44, 3, 15)),
    as.numeric(lubridate::make_date(0, 3, 15)),
    as.numeric(lubridate::make_date(10000, 3, 15)),
    as.numeric(lubridate::make_date(2020, 3, 15))
  ) * 86400 + 3723 - c(0, 0, 0, 330 * 60)
  expect_equal(as.double(x), expected, tolerance = 0)
  expect_equal(
    format(as.POSIXct(x), "%Y-%m-%d %H:%M:%S", tz = "UTC")[3],
    "10000-03-15 01:02:03"
  )
  expect_equal(
    as.Date(x),
    as.Date(c(
      lubridate::make_date(-44, 3, 15), lubridate::make_date(0, 3, 15),
      lubridate::make_date(10000, 3, 15), lubridate::make_date(2020, 3, 14)
    ))
  )
})

test_that("the last millisecond of a day converts to that day", {
  # pinned with ?partial_time_conversion, which describes this case
  x <- as.parttime("2024-03-10T23:59:59.9996Z")
  expect_identical(as.Date(x), as.Date("2024-03-10"))
  expect_identical(format(as.POSIXct(x), "%Y-%m-%d %H:%M:%S", tz = "UTC"), "2024-03-10 23:59:59")
  expect_identical(crayon::strip_style(format(x, quote = FALSE)), "2024-03-10 23:59:59.999")
})

test_that("a fraction below a millisecond is kept, a half millisecond included", {
  base <- as.double(as.parttime("2020-01-01T00:00:00Z"))
  # milliseconds after `base`, to the microsecond: a double near 1.6e9
  # seconds holds about 0.2 microseconds
  ms <- function(text) round((as.double(as.parttime(text)) - base) * 1000, 3)
  expect_identical(ms("2020-01-01T00:00:00.0005Z"), 0.5)
  expect_identical(ms("2020-01-01T00:00:00.0025Z"), 2.5)
  expect_identical(ms("2020-01-01T00:00:00.0004Z"), 0.4)
})
