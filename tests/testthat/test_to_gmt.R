withr::local_options(parttime.assume_tz_offset = 0)

test_that("to_gmt() subtracts the offset", {
  # UTC = local - offset, so a zone ahead of UTC reads earlier and one behind
  # reads later, and the date follows when that crosses midnight.
  cases <- c(
    "2015-04-13T23:30:00+02:00" = "2015-04-13 21:30:00",
    "2015-04-13T02:30:00-05:00" = "2015-04-13 07:30:00",
    "2015-04-13T02:30:00-05:45" = "2015-04-13 08:15:00",  # Nepal, off the hour
    "2015-04-13T01:00:00+02:00" = "2015-04-12 23:00:00",
    "2015-04-13T23:00:00-02:00" = "2015-04-14 01:00:00"
  )
  expect_equal(
    crayon::strip_style(format(to_gmt(as.parttime(names(cases))), quote = FALSE)),
    unname(cases)
  )
})

test_that("to_gmt() agrees with as.POSIXct()", {
  x <- as.parttime("2015-04-13T23:30:00+02:00")
  expect_equal(as.POSIXct(to_gmt(x)), as.POSIXct(x))
})

test_that("a comparison across two recorded offsets is resolved", {
  a <- as.parttime("2015-04-13T10:30:00+02:00")  # 08:30 UTC
  b <- as.parttime("2015-04-13T12:00:00+00:00")  # 12:00 UTC
  expect_equal(c(definitely(a < b), definitely(a > b)), c(TRUE, FALSE))
})

test_that("an unknown offset widens the window by its full range", {
  # An offset spans -12:00 to +14:00, more than a day, so February can precede
  # January once the zone is unknown; two months apart is beyond any offset.
  withr::local_options(parttime.assume_tz_offset = NA)
  # Both sides are length two because comparison does not recycle.
  expect_equal(
    possibly(parttime(2019, c(2, 4)) < parttime(2019, c(1, 1))),
    c(TRUE, FALSE)
  )
})

test_that("a value whose offset is unknown is returned as it is", {
  # Which time it is in UTC depends on the offset, so there is nothing to
  # convert to; the values beside it that have an offset still convert.
  x <- vctrs::vec_c(
    as.parttime("2015-04-13T23:30:00+02:00"),
    parttime(2015, 4, 13, 23, 30, 0, tzhour = NA),
    as.parttime("2015-04-13T02:30:00-05:45"),
    parttime(2015, 4, tzhour = NA),
    parttime(2015, 4, 13, 1, 0, 0, tzhour = 2)
  )
  expect_identical(
    unname(vctrs::field(to_gmt(x), "pttm_mat")),
    rbind(
      c(2015, 4, 13, 21, 30, 0, 0),
      c(2015, 4, 13, 23, 30, 0, NA),
      c(2015, 4, 13, 8, 15, 0, 0),
      c(2015, 4, NA, NA, NA, NA, NA),
      c(2015, 4, 12, 23, 0, 0, 0)
    )
  )

  unknown <- parttime(2015, c(4, 12), c(13, 31), c(23, NA), c(30, NA), c(0.5, NA), tzhour = NA)
  expect_identical(to_gmt(unknown), unknown)

  # the same when the offset is unknown because none is assumed
  withr::local_options(parttime.assume_tz_offset = NA)
  read <- as.parttime(c("2015-04-13T23:30:00", "2015-04-13T23:30:00+02:00", "2015"))
  expect_identical(
    unname(vctrs::field(to_gmt(read), "pttm_mat")),
    rbind(
      c(2015, 4, 13, 23, 30, 0, NA),
      c(2015, 4, 13, 21, 30, 0, 0),
      c(2015, NA, NA, NA, NA, NA, NA)
    )
  )
})

test_that("the bounds of a timespan whose offset is unknown are returned as they are", {
  x <- as.timespan(vctrs::vec_c(
    as.parttime("2015-04-13T23:30:00+02:00"),
    parttime(2015, 4, 13, 23, 30, 0, tzhour = NA)
  ))
  fields <- c("year", "month", "day", "hour", "min", "sec", "tzhour")
  out <- vctrs::field(to_gmt(x), "tmspn_arr")
  expect_identical(
    unname(out[, fields, "lb"]),
    rbind(c(2015, 4, 13, 21, 30, 0, 0), c(2015, 4, 13, 23, 30, 0, NA))
  )
  expect_identical(out[2, , ], vctrs::field(x, "tmspn_arr")[2, , ])
})

test_that("to_gmt() handles missing, single and empty input", {
  expect_identical(to_gmt(as.parttime(character(0))), as.parttime(character(0)))
  expect_identical(is.na(to_gmt(as.parttime(NA))), TRUE)
  expect_identical(
    unname(vctrs::field(to_gmt(as.parttime("2015-04-13T23:30:00+02:00")), "pttm_mat")),
    rbind(c(2015, 4, 13, 21, 30, 0, 0))
  )
  one_unknown <- parttime(2015, 4, 13, 23, 30, 0, tzhour = NA)
  expect_identical(to_gmt(one_unknown), one_unknown)
})

test_that("to_gmt() converts fractional-hour offsets exactly", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  cases <- c(
    "2020-01-01T10:30:00-12:00" = "2020-01-01T22:30:00Z",  # -720 min
    "2020-01-01T10:30:00-05:45" = "2020-01-01T16:15:00Z",  # -345 min
    "2020-01-01T10:30:00-05:10" = "2020-01-01T15:40:00Z",  # -310 min
    "2020-01-01T10:30:00-00:15" = "2020-01-01T10:45:00Z",  #  -15 min
    "2020-01-01T10:30:00+00:00" = "2020-01-01T10:30:00Z",  #    0 min
    "2020-01-01T10:30:00+00:15" = "2020-01-01T10:15:00Z",  #  +15 min
    "2020-01-01T10:30:00+05:10" = "2020-01-01T05:20:00Z",  # +310 min
    "2020-01-01T10:30:00+05:30" = "2020-01-01T05:00:00Z",  # +330 min
    "2020-01-01T10:30:00+05:45" = "2020-01-01T04:45:00Z",  # +345 min
    "2020-01-01T10:30:00+14:00" = "2019-12-31T20:30:00Z",  # +840 min
    "2020-01-01T23:50:00-00:15" = "2020-01-02T00:05:00Z",  #  -15 min across midnight
    "2020-01-01T23:50:00-05:45" = "2020-01-02T05:35:00Z",  # -345 min across midnight
    "2020-01-01T02:15:00+05:30" = "2019-12-31T20:45:00Z",  # +330 min across midnight
    "2020-01-01T02:15:00+05:45" = "2019-12-31T20:30:00Z"   # +345 min across midnight
  )
  x <- as.parttime(names(cases))
  gmt <- to_gmt(x)
  expected <- as.parttime(unname(cases))

  expect_identical(fields_of(gmt), fields_of(expected))
  expect_identical(definitely(x == expected), rep(TRUE, length(cases)))
  expect_identical(definitely(gmt == expected), rep(TRUE, length(cases)))
  expect_equal(
    as.POSIXct(x, tz = "UTC"),
    as.POSIXct(unname(cases), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )

  a <- as.parttime("2020-01-01T10:30:00+05:10")
  b <- as.parttime("2020-01-01T05:20:00Z")
  expect_identical(as.character(to_gmt(as.parttime("2020-01-01T10:30+05:10"))), "2020-01-01T05:20")
  expect_identical(definitely(a == b), TRUE)
  expect_identical(possibly(a < b), FALSE)
  expect_identical(possibly(a > b), FALSE)
})

test_that("to_gmt() leaves a value coarser than its offset at its own offset", {
  x <- c(
    as.parttime(c(
      "2020-01-01T10+05:30", "2020-01-01T10-03:30", "2020-01-01T10+05:00",
      "2020-01-01T10:20+05:30", "2020-01-01T10Z"
    )),
    parttime(2020, 1, 1, tzhour = c(5, -5, 0))
  )
  out <- vctrs::field(to_gmt(x), "pttm_mat")
  expect_identical(
    unname(out[, c("day", "hour", "min", "tzhour")]),
    rbind(
      c(1, 10, NA, 5.5),  # 04:30 to 05:30 UTC: no single hour
      c(1, 10, NA, -3.5),
      c(1, 5, NA, 0),     # whole hours move the hour alone
      c(1, 4, 50, 0),
      c(1, 10, NA, 0),
      c(1, NA, NA, 5),    # a date at an offset has no single UTC date
      c(1, NA, NA, -5),
      c(1, NA, NA, 0)
    )
  )
})

test_that("values to_gmt() leaves unconverted still sort near their instant", {
  x <- as.parttime(c(
    "2020-01-01T05:45Z", "2020-01-01T10+05:30", "2020-01-01T04:00Z", "2020-01-01T06:00Z"
  ))
  # 10+05:30 lies between 04:30Z and 05:30Z; the key places it by the hours of
  # its offset, at 05Z with the minute unknown, after 05:45Z
  expect_identical(order(x), c(3L, 1L, 2L, 4L))
  expect_identical(format(max(x), quote = FALSE), format(x[4], quote = FALSE))
  expect_identical(format(min(x), quote = FALSE), format(x[3], quote = FALSE))
  # `<` sees the uncertainty
  expect_identical(as.logical(x[2] < x[1]), TRUE)
  expect_identical(as.logical(x[2] < as.parttime("2020-01-01T05:00Z")), NA)
})

test_that("to_gmt() carries the day of an unknown year beside other values", {
  x <- c(parttime(2019, 1, 1, 0, tzhour = 1), parttime(NA, 1, 1, 0, 0, tzhour = 14))
  out <- vctrs::field(to_gmt(x), "pttm_mat")
  expect_identical(unname(out[1, ]), c(2018, 12, 31, 23, NA, NA, 0))
  # 1 January 00:00+14:00 is 31 December 10:00 in UTC, in any year
  expect_identical(unname(out[2, ]), c(NA, 12, 31, 10, 0, NA, 0))
  expect_identical(out, vctrs::field(c(to_gmt(x[1]), to_gmt(x[2])), "pttm_mat"))
})
