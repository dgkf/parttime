# Text written without an offset is read as UTC, the package default, whatever
# an earlier test file left in the option.
withr::local_options(parttime.assume_tz_offset = NULL)

# The fields of one bound ("lb" or "ub") as the timespan holds them.
bound_fields <- function(x, bound) {
  matrix(
    vctrs::field(x, "tmspn_arr")[, datetime_parts, bound],
    ncol = length(datetime_parts)
  )
}

# Offsets in minutes that only the time zone database gives, for a date-time in
# local mean time: Manila was 15:56 behind UTC until 1845 and Juneau 15:02
# ahead until 1867.  The partial time is made from its fields, so that the test
# does not depend on the time zone database of the system.
local_mean_offsets <- c(manila = -956, juneau = 902)

test_that("start() and end() carry an offset outside -12:00 to +14:00", {
  for (nm in names(local_mean_offsets)) {
    tzhour <- local_mean_offsets[[nm]] / 60
    x <- new_partial_time(field_matrix_of(1840, 6, 1, 12, 0, 0, tzhour))
    span <- as.timespan(x)

    expect_silent(lb <- start(span))
    expect_silent(ub <- end(span))
    expect_s3_class(lb, "partial_time")
    expect_s3_class(ub, "partial_time")
    expect_identical(field_matrix(lb), matrix(c(1840, 6, 1, 12, 0, 0, tzhour), nrow = 1), info = nm)
    expect_identical(field_matrix(ub), matrix(c(1840, 6, 1, 12, 0, 0, tzhour), nrow = 1), info = nm)
    expect_identical(field_matrix(lb), bound_fields(span, "lb"), info = nm)
    expect_identical(field_matrix(ub), bound_fields(span, "ub"), info = nm)
    expect_identical(is.na(lb), FALSE, info = nm)
    expect_identical(is.na(ub), FALSE, info = nm)
  }
})

test_that("start() and end() of a date-time in local mean time are that date-time", {
  zone <- "Asia/Manila"
  skip_if_not(zone %in% OlsonNames(), paste("the system has no zone", zone))
  ct <- as.POSIXct("1800-01-01 12:00:00", tz = zone)
  skip_if_not(
    identical(format(ct, "%z"), "-1556"),
    paste("the system has no local mean time for", zone)
  )

  x <- as.parttime(ct)
  span <- as.timespan(x)
  expect_silent(lb <- start(span))
  expect_silent(ub <- end(span))
  expect_identical(field_matrix(lb), field_matrix(x))
  expect_identical(field_matrix(ub), field_matrix(x))
})

test_that("start() and end() return the bounds of each element", {
  x <- as.parttime(c("2019", "2020-03-05T10:00:00+05:30", NA))
  span <- as.timespan(x)

  expect_silent(lb <- start(span))
  expect_silent(ub <- end(span))
  expect_identical(
    field_matrix(lb),
    rbind(
      c(2019, NA, NA, NA, NA, NA, 0),
      c(2020, 3, 5, 10, 0, 0, 5.5),
      rep(NA_real_, 7)
    )
  )
  expect_identical(
    field_matrix(ub),
    rbind(
      c(2020, NA, NA, NA, NA, NA, 0),
      c(2020, 3, 5, 10, 0, 0, 5.5),
      rep(NA_real_, 7)
    )
  )
  expect_identical(is.na(lb), c(FALSE, FALSE, TRUE))
  expect_identical(is.na(ub), c(FALSE, FALSE, TRUE))

  # bounds given apart
  span <- timespan(as.parttime("2019-03"), as.parttime("2020"))
  expect_identical(field_matrix(start(span)), field_matrix(as.parttime("2019-03")))
  expect_identical(field_matrix(end(span)), field_matrix(as.parttime("2020")))
})

test_that("start() and end() of an empty, a missing and a one-element timespan", {
  empty <- as.timespan(as.parttime(character(0)))
  expect_silent(lb <- start(empty))
  expect_silent(ub <- end(empty))
  expect_s3_class(lb, "partial_time")
  expect_s3_class(ub, "partial_time")
  expect_identical(length(lb), 0L)
  expect_identical(length(ub), 0L)
  expect_identical(dim(field_matrix(lb)), c(0L, 7L))
  expect_identical(dim(field_matrix(ub)), c(0L, 7L))

  missing <- as.timespan(as.parttime(NA_character_))
  expect_silent(lb <- start(missing))
  expect_silent(ub <- end(missing))
  expect_identical(is.na(lb), TRUE)
  expect_identical(is.na(ub), TRUE)
  expect_identical(field_matrix(lb), bound_fields(missing, "lb"))
  expect_identical(field_matrix(ub), bound_fields(missing, "ub"))

  one <- as.timespan(as.parttime("2019-03-04"))
  expect_identical(field_matrix(start(one)), matrix(c(2019, 3, 4, NA, NA, NA, 0), nrow = 1))
  expect_identical(field_matrix(end(one)), matrix(c(2019, 3, 5, NA, NA, NA, 0), nrow = 1))
})

test_that("loading parttime does not mask stats::start() or stats::end()", {
  expect_false("start" %in% getNamespaceExports("parttime"))
  expect_false("end" %in% getNamespaceExports("parttime"))

  x <- stats::ts(1:10)
  expect_equal(stats::start(x), c(1, 1))
  expect_equal(start(x), c(1, 1))
  expect_equal(stats::end(x), c(10, 1))
  expect_equal(end(x), c(10, 1))

  span <- timespan("2019", "2020")
  expect_s3_class(start(span), "partial_time")
  expect_s3_class(end(span), "partial_time")
  expect_identical(fields_of(start(span)), fields_of(as.parttime("2019")))
  expect_identical(fields_of(stats::start(span)), fields_of(as.parttime("2019")))
  expect_identical(fields_of(end(span)), fields_of(as.parttime("2020")))
  expect_identical(fields_of(stats::end(span)), fields_of(as.parttime("2020")))
})

test_that("29 February of an unknown year ends in a year that has it", {
  span <- vctrs::field(as.timespan(parttime(NA, 2, 29)), "tmspn_arr")
  expect_identical(unname(span[1, c("year", "month", "day"), "ub"]), c(9996, 3, 1))
  span <- vctrs::field(as.timespan(parttime(NA, 2, 29, 10, 30, 15)), "tmspn_arr")
  expect_identical(unname(span[1, c("year", "month", "day", "hour", "min", "sec"), "ub"]), c(9996, 2, 29, 10, 30, 15))
})

test_that("ordering timespans is an error, not an empty or arbitrary answer", {
  x <- c(as.timespan("2019"), as.timespan("2018"))
  for (f in list(sort, order, xtfrm, min, max, range)) {
    expect_error(f(x), "cannot order timespans", class = "parttime_timespan_unsupported")
  }
  expect_error(vctrs::vec_sort(x), class = "parttime_timespan_unsupported")
  expect_error(vctrs::vec_order(x), class = "parttime_timespan_unsupported")
  # rank() compares with `==`, which timespans do not define
  expect_error(rank(x), class = "parttime_undefined_op")
  # ordering by either end works
  expect_identical(order(start(x)), c(2L, 1L))
  expect_identical(format(x[order(end(x))]), rev(format(x)))
})
