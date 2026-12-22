comparison_ops <- c("<", "<=", ">", ">=", "==", "!=")

# ISO 8601 cannot write a field that is unknown before a known one; CDISC
# marks it with a dash
pt <- function(x) {
  cdisc <- grepl("--|T-", x)
  out <- as.parttime(rep(NA_character_, length(x)))
  out[!cdisc] <- as.parttime(x[!cdisc])
  out[cdisc] <- suppressWarnings(as.parttime(x[cdisc], format = parse_cdisc_datetime))
  out
}

compare_as_logical <- function(op, x, y) {
  as.logical(do.call(op, list(x, y)))
}

# Each answer is worked out from the times the two values can denote: TRUE when
# the relation holds for every pair of them, FALSE when it holds for none, NA
# otherwise.  `==` is TRUE only for two single times that coincide.
with_assumed_offset <- rbind(
  # complete values
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-13T10:30:15", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-13T10:30:16", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T10:30:16", y = "2015-04-13T10:30:15", lt = FALSE, le = FALSE, gt = TRUE, ge = TRUE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T10:30:15", y = "2016-04-13T10:30:15", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  # fields unknown at the end: a year is every time from its first midnight up
  # to, not including, the next year's
  data.frame(x = "2015", y = "2015", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015", y = "2016", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015", y = "2015-04-13", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04", y = "2015-05-13", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015", y = "2016-01-01T00:00:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  # the first second of 2015 is in 2015, so it can equal it but not follow it
  data.frame(x = "2015-01-01T00:00:00", y = "2015", lt = NA, le = TRUE, gt = FALSE, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015", y = "2015-01-01T00:00:00", lt = FALSE, le = NA, gt = NA, ge = TRUE, eq = NA, ne = NA),
  # unknown year: 13 April of any year from 0000 to 9999
  data.frame(x = "--04-13", y = "1900-05-13", lt = NA, le = NA, gt = NA, ge = NA, eq = FALSE, ne = TRUE),
  data.frame(x = "--04-13", y = "2015-04-14", lt = NA, le = NA, gt = NA, ge = NA, eq = FALSE, ne = TRUE),
  data.frame(x = "--04-13", y = "2015-04-13", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "--04-13", y = "--04-13", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  # unknown month between a known year and day: the 13th of a month of 2015,
  # no earlier than 13 January and over before 14 December
  data.frame(x = "2015---13", y = "2015-12-14", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015---13", y = "2015-12-13", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015---13", y = "2015-06-20", lt = NA, le = NA, gt = NA, ge = NA, eq = FALSE, ne = TRUE),
  data.frame(x = "2015---13", y = "2015-01-12", lt = FALSE, le = FALSE, gt = TRUE, ge = TRUE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015---13", y = "2016-01-01", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015---13", y = "2015---13", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  # unknown month and day with a known hour: over before 04:00 on 31 December
  data.frame(x = "2020----T03", y = "2020-12-31T04", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  # unknown hour with a known minute: half past an hour, over before 23:31
  data.frame(x = "2015-04-13T-:30", y = "2015-04-13T23:31", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T-:30", y = "2015-04-13T23:30", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04-13T-:30", y = "2015-04-13T10:31", lt = NA, le = NA, gt = NA, ge = NA, eq = FALSE, ne = TRUE),
  # unknown hour with the second known: 23:30:15 is the latest it can be and
  # 00:30:15 the earliest, and it can be either
  data.frame(x = "2015-04-13T-:30:15", y = "2015-04-13T23:30:15", lt = NA, le = TRUE, gt = FALSE, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04-13T-:30:15", y = "2015-04-13T00:30:15", lt = FALSE, le = NA, gt = NA, ge = TRUE, eq = NA, ne = NA),
  # unknown date with a known time
  data.frame(x = "-----T07:15", y = "2015-04-13T07:16", lt = NA, le = NA, gt = NA, ge = NA, eq = FALSE, ne = TRUE),
  data.frame(x = "-----T07:15", y = "2015-04-13T07:15", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  # recorded offsets: 10:30+02:00 is 08:30Z, 10:30-05:00 is 15:30Z,
  # 10:30+05:30 is 05:00Z, 10:30+05:45 is 04:45Z, and 22:00-03:30 is 01:30Z
  # the next day
  data.frame(x = "2015-04-13T10:30:00+02:00", y = "2015-04-13T08:30:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  data.frame(x = "2015-04-13T10:30:00+02:00", y = "2015-04-13T12:00:00+00:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T10:30:00+02:00", y = "2015-04-13T10:30:00-05:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T10:30:00+05:30", y = "2015-04-13T10:30:00+05:45", lt = FALSE, le = FALSE, gt = TRUE, ge = TRUE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T22:00:00-03:30", y = "2015-04-14T01:30:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  # an offset that takes a time back across the first of a month lands in a
  # month of another length: 05:00+14:00 on 1 October is 15:00Z on 30
  # September, 00:30+05:45 on 1 March is 18:45Z on the last of February, and
  # 00:30+14:00 on 1 January is 10:30Z on 31 December
  data.frame(x = "2015-10-01T05:00:00+14:00", y = "2015-09-30T15:00:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  data.frame(x = "2015-10-01T05:00:00+14:00", y = "2015-09-30T16:00:00+00:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-10-01T05:00:00+14:00", y = "2015-09-30T14:59:59+00:00", lt = FALSE, le = FALSE, gt = TRUE, ge = TRUE, eq = FALSE, ne = TRUE),
  data.frame(x = "2016-03-01T00:30:00+05:45", y = "2016-02-29T18:45:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  data.frame(x = "2015-03-01T00:30:00+05:45", y = "2015-02-28T18:45:01+00:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-01-01T00:30:00+14:00", y = "2014-12-31T10:30:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  # and forward across the last: 23:30-12:00 on 31 December is 11:30Z on 1
  # January, and 20:30-03:30 on 30 April is midnight on 1 May
  data.frame(x = "2015-12-31T23:30:00-12:00", y = "2016-01-01T11:30:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  data.frame(x = "2015-04-30T20:30:00-03:30", y = "2015-05-01T00:00:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE)
)

# No offset is recorded or assumed, so each value is read at every offset from
# -12:00 to +14:00, which moves it by up to 26 hours.
with_unknown_offset <- rbind(
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-13T10:30:15", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-16T10:30:15", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13", y = "2015-04-14", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04-13", y = "2015-04-16", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2019-02", y = "2019-01", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2019-04", y = "2019-01", lt = FALSE, le = FALSE, gt = TRUE, ge = TRUE, eq = FALSE, ne = TRUE),
  data.frame(x = "--04-13", y = "2015-04-14", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  # against a recorded offset: 10:30:15 is no later than 22:30:15Z, at -12:00,
  # and no earlier than 20:30:15Z the day before, at +14:00
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-13T22:30:15+00:00", lt = NA, le = TRUE, gt = FALSE, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-13T22:30:16+00:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-12T20:30:15+00:00", lt = FALSE, le = NA, gt = NA, ge = TRUE, eq = NA, ne = NA),
  # 10:00:00 is anywhere from 20:00Z the day before to 22:00Z, and 10:30+02:00
  # is 08:30Z, inside that
  data.frame(x = "2015-04-13T10:00:00", y = "2015-04-13T10:30:00+02:00", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA)
)

expect_comparisons <- function(cases, x = pt(cases$x), y = pt(cases$y)) {
  answers <- as.matrix(cases[, c("lt", "le", "gt", "ge", "eq", "ne")])
  dimnames(answers) <- NULL

  # one pair at a time
  for (i in seq_len(nrow(cases))) {
    info <- paste(cases$x[i], "against", cases$y[i])

    got <- vapply(comparison_ops, compare_as_logical, logical(1), x = x[i], y = y[i])
    expect_identical(unname(got), answers[i, ], info = info)
  }

  # all pairs at once, and resolved: definitely() is TRUE only for an answer
  # of TRUE, possibly() for any answer but FALSE
  for (j in seq_along(comparison_ops)) {
    got <- do.call(comparison_ops[j], list(x, y))
    info <- comparison_ops[j]

    expect_identical(as.logical(got), answers[, j], info = info)
    expect_identical(definitely(got), answers[, j] %in% TRUE, info = info)
    expect_identical(possibly(got), !answers[, j] %in% FALSE, info = info)
  }
}

test_that("comparisons answer for every time two values can denote", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_comparisons(with_assumed_offset)
})

test_that("comparisons allow for an unknown offset", {
  withr::local_options(parttime.assume_tz_offset = NA)
  expect_comparisons(with_unknown_offset)
})

test_that("an unknown offset is compared alike whatever offset parsing assumes", {
  # the values are read with no offset assumed, then compared under each setting
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- pt(with_unknown_offset$x)
  y <- pt(with_unknown_offset$y)

  withr::local_options(parttime.assume_tz_offset = 0)
  expect_comparisons(with_unknown_offset, x, y)

  # the same for values built with their offset given as unknown
  for (assumed in list(0, NA)) {
    withr::local_options(parttime.assume_tz_offset = assumed)
    x <- parttime(2015, 4, 13, 10, 0, 0, NA)

    got <- vapply(comparison_ops, compare_as_logical, logical(1), x = x, y = parttime(2015, 4, 13, 10, 30, 0, 2))
    expect_identical(unname(got), rep(NA, 6))
    got <- vapply(comparison_ops, compare_as_logical, logical(1), x = x, y = x)
    expect_identical(unname(got), rep(NA, 6))
    # 22:00:00Z is the latest it can be, at -12:00
    got <- vapply(comparison_ops, compare_as_logical, logical(1), x = x, y = parttime(2015, 4, 13, 22, 0, 1, 0))
    expect_identical(unname(got), c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE))

    # a year with no offset reaches into the years on either side of it
    got <- vapply(
      comparison_ops, compare_as_logical, logical(1),
      x = parttime(2015, tzhour = NA), y = parttime(2016, tzhour = NA)
    )
    expect_identical(unname(got), rep(NA, 6))
    got <- vapply(
      comparison_ops, compare_as_logical, logical(1),
      x = parttime(2015, tzhour = NA), y = parttime(2017, tzhour = NA)
    )
    expect_identical(unname(got), c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE))

    # an offset that is recorded is not widened
    got <- vapply(
      comparison_ops, compare_as_logical, logical(1),
      x = parttime(2015, 4, 13, 10, 0, 0, 0), y = parttime(2015, 4, 13, 10, 30, 0, 2)
    )
    expect_identical(unname(got), c(FALSE, FALSE, TRUE, TRUE, FALSE, TRUE))
  }
})

test_that("the reported comparisons are no longer settled by a year or a day nobody recorded", {
  withr::local_options(parttime.assume_tz_offset = 0)
  a <- parttime(year = NA, month = 4, day = 13)

  expect_false(definitely(a < parttime(year = 1900, month = 5, day = 13)))
  expect_true(possibly(a < parttime(year = 1900, month = 5, day = 13)))
  expect_true(definitely(a != as.parttime("2015-04-14")))
  expect_true(possibly(a == as.parttime("2015-04-13")))
  expect_false(possibly(a == as.parttime("2015-04-14")))
})

test_that("partial values recorded at different offsets are compared as times", {
  withr::local_options(parttime.assume_tz_offset = 0)

  # 13 April at +02:00 runs from 22:00Z on the 12th to 22:00Z on the 13th
  x <- parttime(2015, 4, 13, tzhour = 2)
  got <- vapply(comparison_ops, compare_as_logical, logical(1), x = x, y = parttime(2015, 4, 14, tzhour = 0))
  expect_identical(unname(got), c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE))
  got <- vapply(comparison_ops, compare_as_logical, logical(1), x = x, y = parttime(2015, 4, 13, tzhour = 0))
  expect_identical(unname(got), rep(NA, 6))

  # 13 April at -05:00 ends at 05:00Z on the 14th, after 14 April at +05:30
  # began at 18:30Z on the 13th: the days differ as written and still overlap
  got <- vapply(
    comparison_ops, compare_as_logical, logical(1),
    x = parttime(2015, 4, 13, tzhour = -5), y = parttime(2015, 4, 14, tzhour = 5.5)
  )
  expect_identical(unname(got), rep(NA, 6))

  # 1 October at +14:00 begins at 10:00Z on 30 September
  x <- parttime(2015, 10, 1, tzhour = 14)
  got <- vapply(comparison_ops, compare_as_logical, logical(1), x = x, y = parttime(2015, 9, 30, 10, 0, 0, 0))
  expect_identical(unname(got), c(FALSE, NA, NA, TRUE, NA, NA))
  got <- vapply(comparison_ops, compare_as_logical, logical(1), x = x, y = parttime(2015, 9, 30, 9, 59, 59, 0))
  expect_identical(unname(got), c(FALSE, FALSE, TRUE, TRUE, FALSE, TRUE))

  # 00:59+02:00 on a day of April is 22:59Z on a day from 31 March to 29
  # April, and on a day of March it is 22:59Z from 28 February to 30 March
  got <- vapply(
    comparison_ops, compare_as_logical, logical(1),
    x = parttime(2015, 4, NA, 0, 59, 0, 2), y = parttime(2015, 3, NA, 0, 59, 0, 2)
  )
  expect_identical(unname(got), c(FALSE, FALSE, TRUE, TRUE, FALSE, TRUE))
})

test_that("comparisons to a resolution use the fields down to it", {
  withr::local_options(parttime.assume_tz_offset = 0)

  expect_true(definitely(parttime(2019) == parttime(2019), by = "year"))

  same_day <- as.parttime("2015-04-13") == as.parttime("2016-04-13")
  expect_identical(as.logical(same_day, res = "year"), FALSE)
  expect_identical(as.logical(same_day, res = "month"), FALSE)
  expect_identical(as.logical(same_day, res = "day"), FALSE)

  next_day <- as.parttime("2015-04-13") != as.parttime("2015-04-14")
  expect_identical(as.logical(next_day, res = "month"), FALSE)
  expect_identical(as.logical(next_day, res = "day"), TRUE)

  unknown_year <- pt("--04-13") == as.parttime("2015-04-14")
  expect_identical(as.logical(unknown_year, res = "year"), NA)
  expect_identical(as.logical(unknown_year, res = "month"), NA)
  expect_identical(as.logical(unknown_year, res = "day"), FALSE)

  # truncated to the year both are 2015, and 2015 is not before 2015
  before <- as.parttime("2015-04") < as.parttime("2015-06")
  expect_identical(as.logical(before, res = "year"), FALSE)
  expect_identical(as.logical(before, res = "month"), TRUE)

  # an unknown offset can move a value into the year before or after
  withr::local_options(parttime.assume_tz_offset = NA)
  expect_false(definitely(parttime(2019) == parttime(2019), by = "year"))
})

test_that("a timespan ends where the times its value can denote end", {
  withr::local_options(parttime.assume_tz_offset = 0)

  # the 13th of an unknown month of 2015 is over as 14 December begins
  arr <- vctrs::field(as.timespan(pt("2015---13")), "tmspn_arr")
  expect_equal(unname(arr[1, c("year", "month", "day", "hour"), "ub"]), c(2015, 12, 14, NA))
  expect_equal(unname(arr[1, "inclusive", ]), c(1, 0))
  expect_equal(unname(arr[1, c("year", "month", "day"), "lb"]), c(2015, NA, 13))

  # an unknown year runs to the last year there is
  arr <- vctrs::field(as.timespan(pt("--04-13")), "tmspn_arr")
  expect_equal(unname(arr[1, c("year", "month", "day"), "ub"]), c(9999, 4, 14))

  # an unknown day takes the length of its month
  arr <- vctrs::field(as.timespan(pt("2015-02--T03")), "tmspn_arr")
  expect_equal(unname(arr[1, c("year", "month", "day", "hour"), "ub"]), c(2015, 2, 28, 4))

  # fields unknown only at the end step on as they did
  arr <- vctrs::field(as.timespan(as.parttime(c("2015", "2015-12", "2015-12-31"))), "tmspn_arr")
  expect_equal(unname(arr[, "year", "ub"]), c(2016, 2016, 2016))
  expect_equal(unname(arr[, "month", "ub"]), c(NA, 1, 1))
  expect_equal(unname(arr[, "day", "ub"]), c(NA, NA, 1))
  expect_equal(unname(arr[, "inclusive", "ub"]), c(0, 0, 0))

  # a value known to the second is one time, and its span ends on it
  for (x in list(as.timespan(as.parttime("2015-04-13T10:30:15")), as.timespan("2015-04-13T10:30:15"))) {
    arr <- vctrs::field(x, "tmspn_arr")
    expect_equal(arr[1, , "ub"], arr[1, , "lb"])
    expect_equal(unname(arr[1, "inclusive", ]), c(1, 1))
  }
})

test_that("timespans are compared by their bounds", {
  withr::local_options(parttime.assume_tz_offset = 0)
  instant <- as.timespan("2015-04-13T10:30:15")

  expect_identical(as.logical(instant <= instant), TRUE)
  expect_identical(as.logical(instant < instant), FALSE)
  expect_identical(as.logical(instant < as.timespan("2015-04-13T10:30:16")), TRUE)
  expect_identical(as.logical(as.timespan("2015") < as.timespan("2016")), TRUE)
  expect_identical(as.logical(as.timespan("2015") < as.timespan("2015-06")), NA)

  # an inclusive end is the whole of its last field
  through_2016 <- timespan("2015", "2016", inclusive = c(TRUE, TRUE))
  expect_identical(as.logical(through_2016 < as.timespan("2016-06")), NA)
  expect_identical(as.logical(through_2016 < as.timespan("2017")), TRUE)

  # a span with no end is not before anything
  from_2015 <- timespan("2015", NA)
  expect_identical(as.logical(from_2015 < as.timespan("2017")), NA)
  expect_identical(as.logical(from_2015 > as.timespan("2014")), TRUE)
})

test_that("a value with no known field is not placed before the others", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime("2015-04-13")

  expect_identical(as.logical(parttime(NA) < x), NA)
  expect_identical(as.logical(x > parttime(NA)), NA)
})

test_that("comparing empty vectors gives an empty answer", {
  withr::local_options(parttime.assume_tz_offset = 0)
  none <- as.parttime(character(0))

  for (op in comparison_ops) {
    got <- do.call(op, list(none, none))
    expect_identical(as.logical(got), logical(0), info = op)
    expect_identical(definitely(got), logical(0), info = op)
    expect_identical(possibly(got), logical(0), info = op)
  }
})

# The same answers by enumeration instead of by hand.  The date fields of a
# value allow a set of days and its time fields a set of times of day, and the
# value can denote any of the one at any of the other.
#
# An unknown year is any year of `years`, which only has to pass the known
# years on both sides to stand for 0000 to 9999.
enumerated_days <- function(year, month, day, years) {
  days <- seq(
    as.Date(sprintf("%d-01-01", min(years))),
    as.Date(sprintf("%d-12-31", max(years))),
    by = "day"
  )
  at <- as.POSIXlt(days)
  allowed <- (is.na(year) | at$year + 1900 == year) &
    (is.na(month) | at$mon + 1 == month) &
    (is.na(day) | at$mday == day)
  as.numeric(days)[allowed]
}

# Every whole second of a day and, for an unknown second, half a second past
# the last whole one: an unknown second runs up to, not including, the next
# minute.
enumerated_seconds <- function(hour, min, sec) {
  secs <- c(0:86399, 0:1439 * 60 + 59.5)
  allowed <- (is.na(hour) | secs %/% 3600 == hour) &
    (is.na(min) | secs %/% 60 %% 60 == min) &
    (is.na(sec) | secs %% 60 == sec)
  secs[allowed]
}

shares_a_member <- function(a, b) {
  any(a %in% b)
}

# TRUE where a relation holds for every pair of times, FALSE where it holds for
# none
three_valued <- function(every, none) {
  ifelse(every, TRUE, ifelse(none, FALSE, NA))
}

# which of three fields are unknown, in each of the eight combinations
unknown_of_three <- as.matrix(expand.grid(c(FALSE, TRUE), c(FALSE, TRUE), c(FALSE, TRUE)))

with_unknown_fields <- function(fields) {
  out <- matrix(fields, nrow(unknown_of_three), 3, byrow = TRUE)
  out[unknown_of_three] <- NA
  out
}

# A complete time with each combination of its fields unknown, bar the one that
# leaves none known: the values, and the days and seconds each can denote.
enumerate_partial <- function(base, years) {
  dates <- with_unknown_fields(base[1:3])
  times <- with_unknown_fields(base[4:6])
  forms <- expand.grid(date = seq_len(8), time = seq_len(8))
  forms <- forms[!(forms$date == 8 & forms$time == 8), ]

  days <- Map(enumerated_days, dates[, 1], dates[, 2], dates[, 3], MoreArgs = list(years = years))
  secs <- Map(enumerated_seconds, times[, 1], times[, 2], times[, 3])

  list(
    value = parttime(
      dates[forms$date, 1], dates[forms$date, 2], dates[forms$date, 3],
      times[forms$time, 1], times[forms$time, 2], times[forms$time, 3],
      tzhour = 0
    ),
    date = forms$date,
    time = forms$time,
    days = days,
    secs = secs,
    earliest = vapply(days, min, numeric(1))[forms$date] * 86400 + vapply(secs, min, numeric(1))[forms$time],
    latest = vapply(days, max, numeric(1))[forms$date] * 86400 + vapply(secs, max, numeric(1))[forms$time],
    single = (lengths(days)[forms$date] == 1) & (lengths(secs)[forms$time] == 1)
  )
}

# every form of `x` against every form of `y`: what the package answers and
# what the enumerated times give
expect_enumerated_comparisons <- function(x, y, years) {
  x <- enumerate_partial(x, years)
  y <- enumerate_partial(y, years)
  pairs <- expand.grid(x = seq_along(x$value), y = seq_along(y$value))
  i <- pairs$x
  j <- pairs$y

  kinds <- expand.grid(x = seq_len(8), y = seq_len(8))
  day_shared <- matrix(mapply(shares_a_member, x$days[kinds$x], y$days[kinds$y]), 8, 8)
  sec_shared <- matrix(mapply(shares_a_member, x$secs[kinds$x], y$secs[kinds$y]), 8, 8)
  shared <- day_shared[cbind(x$date[i], y$date[j])] & sec_shared[cbind(x$time[i], y$time[j])]

  eq <- three_valued(x$single[i] & y$single[j] & shared, !shared)
  expected <- cbind(
    three_valued(x$latest[i] < y$earliest[j], x$earliest[i] >= y$latest[j]),
    three_valued(x$latest[i] <= y$earliest[j], x$earliest[i] > y$latest[j]),
    three_valued(y$latest[j] < x$earliest[i], y$earliest[j] >= x$latest[i]),
    three_valued(y$latest[j] <= x$earliest[i], y$earliest[j] > x$latest[i]),
    eq,
    !eq
  )

  got <- vapply(comparison_ops, compare_as_logical, logical(nrow(pairs)), x = x$value[i], y = y$value[j])
  expect_identical(unname(got), unname(expected))
}

test_that("comparisons agree with the enumerated times of every partial form", {
  withr::local_options(parttime.assume_tz_offset = 0)
  years <- 2013:2018

  # a time against itself, the second after it, and the latest and the
  # earliest it can be with its month and hour unknown
  at <- c(2015, 4, 13, 10, 30, 15)
  expect_enumerated_comparisons(at, at, years)
  expect_enumerated_comparisons(at, c(2015, 4, 13, 10, 30, 16), years)
  expect_enumerated_comparisons(at, c(2015, 12, 13, 23, 30, 15), years)
  expect_enumerated_comparisons(at, c(2015, 1, 13, 0, 30, 15), years)

  # the last second of a year against the first of the next
  expect_enumerated_comparisons(c(2015, 12, 31, 23, 59, 59), c(2016, 1, 1, 0, 0, 0), years)
})

test_that("an unknown year and an open end are unbounded in a comparison", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # March of an unknown year can be before year -1 or after 10001
  expect_identical(as.logical(parttime(month = 3) < parttime(-1, 1, 1, tzhour = 0)), NA)
  expect_identical(as.logical(parttime(month = 3) > parttime(10001, 1, 1, tzhour = 0)), NA)
  expect_identical(as.logical(parttime(NA, 2, 29) < parttime(9999, 3, 1, tzhour = 0)), NA)
  expect_identical(as.logical(parttime(month = 3) == parttime(-1, 3, 4, tzhour = 0)), NA)

  # an open start reaches before -0044, as includes() finds
  early <- as.timespan("-0044-03-15")
  to_2015 <- timespan(NA, "2015")
  expect_identical(includes(to_2015, early), TRUE)
  expect_identical(as.logical(early < to_2015), NA)
  expect_identical(as.logical(early > to_2015), NA)
  # an open end reaches past the last second of 9999
  expect_identical(
    as.logical(timespan("2015", NA) < as.timespan("9999-12-31T23:59:59-12:00")),
    NA
  )
  # a bounded side still decides
  expect_identical(as.logical(as.timespan("2015") < timespan(NA, "2010")), FALSE)
  expect_identical(as.logical(as.timespan("2015") > timespan(NA, "2010")), TRUE)
  expect_identical(as.logical(timespan("2015", NA) > as.timespan("2010")), TRUE)
  # an unknown year with a known end is bounded above by it
  expect_identical(
    as.logical(timespan(parttime(month = 3), as.parttime("2020")) < as.timespan("2021")),
    TRUE
  )
})

test_that("an end given in or after 9996 is a bound, as \"9999\" for ongoing is", {
  withr::local_options(parttime.assume_tz_offset = 0)
  later <- timespan(parttime(10001), parttime(10002))
  expect_identical(as.logical(timespan(NA, "9999") < later), TRUE)
  expect_identical(as.logical(timespan(parttime(NA, 3, 1), "9999-06-01") < later), TRUE)
  expect_identical(as.logical(timespan(parttime(NA, 3, 1), "9996-06-01") < later), TRUE)
  # the end that the timespan of an unknown year is given stays open
  expect_identical(as.logical(parttime(NA, 3, 1) < parttime(10001)), NA)
})

test_that("a timespan keeps its open end through combining, subsetting and recycling", {
  spans <- as.timespan(c(parttime(NA, 3, 1), parttime(2019)))
  open_end <- function(x) vctrs::field(x, "tmspn_open_end")
  expect_identical(open_end(spans), c(TRUE, FALSE))
  expect_identical(open_end(c(spans, spans[2:1])), c(TRUE, FALSE, FALSE, TRUE))
  expect_identical(open_end(rep(spans[1], 3)), c(TRUE, TRUE, TRUE))
  expect_identical(open_end(vctrs::vec_recycle(spans[1], 2)), c(TRUE, TRUE))
  # an end given explicitly, or a missing value, is not open
  expect_identical(open_end(timespan(parttime(NA, 3, 1), "9999")), FALSE)
  expect_identical(open_end(as.timespan(parttime(NA))), FALSE)
  expect_identical(open_end(as.timespan(vctrs::field(spans, "tmspn_arr"))), c(FALSE, FALSE))
})

test_that("an unknown offset leaves uncertain every field its shift can change", {
  fields <- function(cmp) unname(attr(cmp, "pttm_lgl")[1, c("year", "month", "day", "hour", "min")])
  on_new_year <- parttime(2019, 1, 1, tzhour = NA)
  in_2019 <- parttime(2019, tzhour = NA)
  mid_june <- parttime(2019, 6, 15, tzhour = NA)
  # -12 to +14 hours can take 1 January into 2018 and 2019 into 2018 or 2020
  expect_identical(definitely(on_new_year == on_new_year, by = "year"), FALSE)
  expect_identical(definitely(in_2019 == in_2019, by = "year"), FALSE)
  expect_identical(fields(on_new_year == on_new_year), rep(NA, 5))
  # 15 June is the 14th to the 16th in UTC, but in June of 2019 either way
  expect_identical(fields(mid_june == mid_june), c(TRUE, TRUE, NA, NA, NA))
  expect_identical(definitely(mid_june == mid_june, by = "month"), TRUE)
  # a time of day can move the day as well
  at_ten <- parttime(2019, 6, 15, 10, 30, tzhour = NA)
  expect_identical(fields(at_ten == at_ten), c(TRUE, TRUE, NA, NA, NA))
  # a known offset leaves every field as it is
  known <- parttime(2019, 1, 1, tzhour = 0)
  expect_identical(fields(known == known), c(TRUE, TRUE, TRUE, NA, NA))
})

test_that("an ordering by a field compares the values truncated to it", {
  withr::local_options(parttime.assume_tz_offset = 0)
  by_field <- function(cmp) unname(attr(cmp, "pttm_lgl")[1, c("year", "month", "day", "sec")])
  pt_ <- as.parttime

  expect_identical(by_field(pt_("2019") < pt_("2020")), c(TRUE, TRUE, TRUE, TRUE))
  expect_identical(definitely(pt_("2019") < pt_("2020"), by = "year"), TRUE)
  expect_identical(by_field(pt_("2019-05") < pt_("2019-06")), c(FALSE, TRUE, TRUE, TRUE))
  expect_identical(definitely(pt_("2019-05") < pt_("2019-06"), by = "month"), TRUE)
  expect_identical(by_field(pt_("2019-05") <= pt_("2019-06")), c(TRUE, TRUE, TRUE, TRUE))
  expect_identical(by_field(pt_("2019-06") > pt_("2019-05")), c(FALSE, TRUE, TRUE, TRUE))
  expect_identical(by_field(pt_("2019-06") >= pt_("2019-05")), c(TRUE, TRUE, TRUE, TRUE))
  # a field unknown in one value is uncertain from that field on
  expect_identical(by_field(pt_("2019") < pt_("2019-06")), c(FALSE, NA, NA, NA))
  expect_identical(by_field(pt_("2019") <= pt_("2019-06")), c(TRUE, NA, NA, NA))
  # the last column is the times themselves: the first second of 2015 can be
  # any of the times of 2015 or not
  expect_identical(by_field(pt_("2015-01-01T00:00:00") < pt_("2015")), c(FALSE, NA, NA, NA))
  # a value with an offset is truncated in UTC: 23:00-05:00 is the next day
  expect_identical(
    by_field(pt_("2019-12-31T23:00-05:00") > pt_("2019-12-31T23:00Z")),
    c(TRUE, TRUE, TRUE, TRUE)
  )
})

test_that("an empty timespan is compared at its one bound", {
  t0 <- "2019-01-01T00:00:00Z"
  empty <- timespan(t0, t0)
  point <- timespan(t0, t0, c(TRUE, TRUE))
  for (by in c("year", "month", "day", "hour", "min")) {
    expect_identical(definitely(empty < point, by = by), FALSE)
    expect_identical(possibly(empty < point, by = by), FALSE)
    expect_identical(definitely(empty <= point, by = by), TRUE)
  }
})
