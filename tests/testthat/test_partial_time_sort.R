# Text written without an offset is read as UTC, the package default, whatever
# an earlier test file left in the option.
withr::local_options(parttime.assume_tz_offset = NULL)

ymd <- function(x) unname(vctrs::field(x, "pttm_mat")[, c("year", "month", "day"), drop = FALSE])

test_that("base order() and sort() agree with vctrs", {
  x <- as.parttime(c("2015-04-13", "2015", "2015-04", "2014-12-31"))
  expect_equal(order(x), vctrs::vec_order(x))
  expect_equal(ymd(sort(x)), ymd(vctrs::vec_sort(x)))
})

test_that("ordering is by component, most significant first", {
  x <- as.parttime(c("2015-04-13", "2015", "2015-04", "2014-12-31"))
  # 2014-12-31 is earliest, then the 2015 values, a value saying more before
  # one saying less because an absent component sorts last.
  expect_equal(order(x), c(4L, 1L, 3L, 2L))
  expect_equal(
    ymd(sort(x)),
    matrix(
      c(2014, 12, 31,
        2015,  4, 13,
        2015,  4, NA,
        2015, NA, NA),
      nrow = 4, byrow = TRUE
    )
  )
})

test_that("a missing value ranks NA so sort() drops it", {
  x <- as.parttime(c("2015-04-13", NA, "2014-01-01"))
  expect_equal(is.na(xtfrm(x)), c(FALSE, TRUE, FALSE))
  expect_equal(length(sort(x)), 2L)
  expect_equal(ymd(sort(x)), matrix(c(2014, 1, 1, 2015, 4, 13), nrow = 2, byrow = TRUE))
  expect_equal(length(sort(x, na.last = TRUE)), 3L)
})

test_that("degenerate input", {
  expect_equal(xtfrm(as.parttime(character(0))), integer(0))
  expect_equal(xtfrm(as.parttime("2015")), 1L)
  expect_equal(length(sort(as.parttime(character(0)))), 0L)
})

test_that("c() concatenates and keeps the class", {
  a <- as.parttime("2015-04")
  b <- as.parttime(c("2016-08-01", "2014"))
  out <- c(a, b)
  expect_s3_class(out, "partial_time")
  expect_equal(length(out), 3L)
  expect_equal(
    ymd(out),
    matrix(c(2015, 4, NA, 2016, 8, 1, 2014, NA, NA), nrow = 3, byrow = TRUE)
  )
})

test_that("c() round-trips through a subset", {
  x <- as.parttime(c("2015", "2015-04", "2015-04-13"))
  expect_equal(ymd(c(x[1], x[3])), ymd(x[c(1, 3)]))
})

# Complete values whose order as written differs from their order in time.
# `utc` is the same instant written in UTC, worked out by hand.
offset_cases <- rbind(
  data.frame(text = "2020-01-01T10:00:00+05:00", utc = "2020-01-01 05:00:00"),
  data.frame(text = "2020-01-01T08:00:00Z", utc = "2020-01-01 08:00:00"),
  data.frame(text = "2019-12-31T23:00:00-05:00", utc = "2020-01-01 04:00:00"),
  data.frame(text = "2020-01-01T03:00:00Z", utc = "2020-01-01 03:00:00"),
  data.frame(text = "2020-01-01T00:30:00+05:30", utc = "2019-12-31 19:00:00"),
  data.frame(text = "2019-12-31T20:15:00-05:45", utc = "2020-01-01 02:00:00"),
  data.frame(text = "2020-01-01T12:00:00+14:00", utc = "2019-12-31 22:00:00"),
  data.frame(text = "2019-12-31T13:00:00-12:00", utc = "2020-01-01 01:00:00"),
  data.frame(text = "2020-03-01T00:30:00+01:00", utc = "2020-02-29 23:30:00"),
  data.frame(text = "2021-03-01T00:30:00+01:00", utc = "2021-02-28 23:30:00")
)
offset_cases$instant <- as.POSIXct(offset_cases$utc, tz = "UTC")

test_that("the order key is the date and time in UTC", {
  x <- as.parttime(offset_cases$text)
  lt <- as.POSIXlt(offset_cases$instant)
  expect_identical(
    vctrs::vec_proxy_compare(x),
    data.frame(
      year = lt$year + 1900,
      month = lt$mon + 1,
      day = as.numeric(lt$mday),
      hour = as.numeric(lt$hour),
      min = as.numeric(lt$min),
      sec = lt$sec
    )
  )
})

test_that("order() and sort() follow the time denoted, not the time written", {
  x <- as.parttime(offset_cases$text)
  expected <- order(offset_cases$instant)

  # the table is one where reading the values as written gives another order
  expect_false(identical(order(offset_cases$text), expected))

  expect_identical(order(x), expected)
  expect_identical(vctrs::vec_order(x), expected)
  expect_identical(field_matrix(sort(x)), field_matrix(x)[expected, ])
  expect_identical(field_matrix(vctrs::vec_sort(x)), field_matrix(x)[expected, ])
  expect_identical(field_matrix(sort(x, decreasing = TRUE)), field_matrix(x)[rev(expected), ])
  expect_identical(order(x, decreasing = TRUE), rev(expected))

  # the values keep the offsets they were written with
  expect_identical(sort(field_matrix(x)[, 7]), sort(field_matrix(sort(x))[, 7]))
})

test_that("10:00+05:00 sorts before 08:00Z on the same day", {
  x <- as.parttime(c("2020-01-01T08:00Z", "2020-01-01T10:00+05:00"))
  expect_identical(order(x), c(2L, 1L))
  expect_identical(field_matrix(sort(x))[, 4], c(10, 8))
})

test_that("sort() agrees with `<` on every pair of complete values", {
  x <- as.parttime(offset_cases$text)
  pairs <- expand.grid(i = seq_along(x), j = seq_along(x))
  less <- as.logical(x[pairs$i] < x[pairs$j])

  # `<` itself agrees with the instants worked out by hand
  expect_identical(less, offset_cases$instant[pairs$i] < offset_cases$instant[pairs$j])

  ranks <- xtfrm(x)
  expect_identical(ranks[pairs$i] < ranks[pairs$j], less)

  sorted <- sort(x)
  later <- pairs$i > pairs$j
  expect_identical(
    as.logical(sorted[pairs$i[later]] < sorted[pairs$j[later]]),
    rep(FALSE, sum(later))
  )
})

test_that("values at the same time share a rank", {
  x <- as.parttime(c(
    "2020-01-01T10:00:00+05:00", "2020-01-01T04:00:00Z",
    "2020-01-01T05:00:00Z", "2020-01-01T06:00:00+01:00"
  ))
  expect_identical(xtfrm(x), c(2L, 1L, 2L, 2L))
  # so a second key decides among them
  expect_identical(order(x, c(3, 1, 2, 1)), c(2L, 4L, 3L, 1L))
  expect_identical(order(x), c(2L, 1L, 3L, 4L))
})

test_that("a value with an unknown offset is placed as written", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c(
    "2020-01-01T06:00:00",
    "2020-01-01T10:00:00+05:00",
    "2020-01-01T07:00:00Z",
    "2020-01-01T09:30:00"
  ))
  expect_identical(field_matrix(x)[, 7], c(NA, 5, 0, NA))
  expect_identical(vctrs::vec_proxy_compare(x)$hour, c(6, 5, 7, 9))
  expect_identical(vctrs::vec_proxy_compare(x)$min, c(0, 0, 0, 30))
  expect_identical(order(x), c(2L, 1L, 3L, 4L))
  expect_identical(vctrs::vec_order(x), c(2L, 1L, 3L, 4L))
  expect_identical(field_matrix(sort(x)), field_matrix(x)[c(2, 1, 3, 4), ])

  # every offset unknown: the order as written
  y <- as.parttime(c("2020-01-02T01:00:00", "2020-01-01T23:00:00", "2020-01-01T08:00:00"))
  expect_identical(field_matrix(y)[, 7], c(NA_real_, NA_real_, NA_real_))
  expect_identical(order(y), c(3L, 2L, 1L))
})

test_that("a value with no time of day is placed by its date as written", {
  x <- parttime(year = 2020, month = 1, day = c(2, 1, 2), tzhour = c(5, -5, 0))
  expect_identical(
    vctrs::vec_proxy_compare(x),
    data.frame(
      year = c(2020, 2020, 2020), month = c(1, 1, 1), day = c(2, 1, 2),
      hour = NA_real_, min = NA_real_, sec = NA_real_
    )
  )
  expect_identical(order(x), c(2L, 1L, 3L))
})

test_that("the order key of an empty, a one-element and a missing value", {
  empty_key <- data.frame(
    year = numeric(0), month = numeric(0), day = numeric(0),
    hour = numeric(0), min = numeric(0), sec = numeric(0)
  )
  expect_identical(vctrs::vec_proxy_compare(as.parttime(character(0))), empty_key)
  expect_identical(order(as.parttime(character(0))), integer(0))

  one <- as.parttime("2020-01-01T10:00:00+05:00")
  expect_identical(vctrs::vec_proxy_compare(one)$hour, 5)
  expect_identical(order(one), 1L)
  expect_identical(field_matrix(sort(one)), field_matrix(one))

  x <- as.parttime(c("2020-01-01T10:00:00+05:00", NA, "2020-01-01T04:00:00Z"))
  expect_identical(xtfrm(x), c(2L, NA, 1L))
  expect_identical(order(x), c(3L, 1L, 2L))
  expect_identical(field_matrix(sort(x)), field_matrix(x)[c(3, 1), ])
})

test_that("dplyr::arrange() uses the same order", {
  skip_if_not_installed("dplyr")
  x <- as.parttime(offset_cases$text)
  d <- data.frame(row = seq_along(x))
  d$x <- x
  expect_identical(dplyr::arrange(d, x)$row, order(offset_cases$instant))
})
