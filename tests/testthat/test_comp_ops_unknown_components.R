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
  data.frame(x = "2015-04-13T22:00:00-03:30", y = "2015-04-14T01:30:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE)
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
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-12T20:30:15+00:00", lt = FALSE, le = NA, gt = NA, ge = TRUE, eq = NA, ne = NA)
)

expect_comparisons <- function(cases) {
  answers <- as.matrix(cases[, c("lt", "le", "gt", "ge", "eq", "ne")])
  dimnames(answers) <- NULL

  # one pair at a time
  for (i in seq_len(nrow(cases))) {
    x <- pt(cases$x[i])
    y <- pt(cases$y[i])
    info <- paste(cases$x[i], "against", cases$y[i])

    got <- vapply(comparison_ops, compare_as_logical, logical(1), x = x, y = y)
    expect_identical(unname(got), answers[i, ], info = info)
  }

  # all pairs at once, and resolved: definitely() is TRUE only for an answer
  # of TRUE, possibly() for any answer but FALSE
  x <- pt(cases$x)
  y <- pt(cases$y)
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

  before <- as.parttime("2015-04") < as.parttime("2015-06")
  expect_identical(as.logical(before, res = "year"), NA)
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
