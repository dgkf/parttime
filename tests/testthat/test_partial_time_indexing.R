test_that("parttime indexing works with base indexing operators", {
  expect_silent(withr::with_options(list(parttime.assume_tz_offset = 0), {
    pttms_1 <- as.parttime(iso8601_dates[[1]])
    pttms_1_3 <- as.parttime(iso8601_dates[1:3])
    pttms <- as.parttime(iso8601_dates, warn = FALSE)
  }))

  # rownames are kept when indexing
  expect_equal(names(pttms[, "year"]), iso8601_dates)

  # indexing by field
  expect_equal(unname(pttms[, "year"]), c(NA, 2000 + 1:14))

  # indexing with multiple fields
  expect_equal(
    unname(pttms[, c("year", "month")]),
    cbind(c(NA, 2000 + 1:14), c(NA, NA, 3, 4, NA, 6, 7, 8, 9, 10, 11, 12, 1, 2, 3))
  )

  expect_equal(colnames(pttms[, c("year", "month")]), c("year", "month"))
  expect_equal(rownames(pttms[, c("year", "month")]), iso8601_dates)

  # indexing rows with multiple fields
  expect_equal(
    unname(pttms[1:2, c("year", "month")]),
    cbind(c(NA, 2001), c(NA, NA))
  )

  # indexing individual values
  expect_equal(pttms[[3L, "year"]], 2002)

  # indexing without field names subsets as vector
  expect_equal(pttms[1:3], pttms_1_3)

  # indexing individual value without field
  expect_equal(pttms[[1]], pttms_1)
})

test_that("a partial_time has a length and no dimensions", {
  x <- as.parttime(c("2019", "2020-02", "2021-03-04", "2022-05"))
  expect_null(dim(x))
  expect_identical(length(x), 4L)
  expect_identical(seq_along(x), 1:4)
  expect_identical(NROW(x), 4L)
  expect_identical(NCOL(x), 1L)

  expect_null(dim(as.parttime(character(0))))
  expect_identical(length(as.parttime(character(0))), 0L)
  expect_identical(seq_along(as.parttime(character(0))), integer(0))
})

test_that("head() and tail() take elements from either end", {
  x <- as.parttime(c("2019", "2020-02", "2021-03-04", "2022-05"))
  cases <- rbind(
    data.frame(n = 0L),
    data.frame(n = 1L),
    data.frame(n = 2L),
    data.frame(n = 4L),
    data.frame(n = 6L),
    data.frame(n = -1L),
    data.frame(n = -3L),
    data.frame(n = -4L),
    data.frame(n = -6L)
  )
  for (n in cases$n) {
    expect_identical(head(x, n), x[head(seq_along(x), n)], info = n)
    expect_identical(tail(x, n), x[tail(seq_along(x), n)], info = n)
  }

  # known answers, read from the year field
  years <- function(x) unname(x[, "year"])
  expect_identical(years(head(x, 2)), c(2019, 2020))
  expect_identical(years(tail(x, 2)), c(2021, 2022))
  expect_identical(years(head(x, -1)), c(2019, 2020, 2021))
  expect_identical(years(tail(x, -1)), c(2020, 2021, 2022))
  expect_identical(years(head(x)), c(2019, 2020, 2021, 2022))
  expect_s3_class(head(x, 2), "partial_time")
  expect_s3_class(tail(x, 2), "partial_time")
})

test_that("head() and tail() of an empty, a one-element and a missing value", {
  empty <- as.parttime(character(0))
  expect_identical(head(empty, 2), empty)
  expect_identical(tail(empty, 2), empty)
  expect_identical(head(empty, -2), empty)

  one <- as.parttime("2019-05")
  expect_identical(head(one, 2), one)
  expect_identical(tail(one, 2), one)
  expect_identical(length(head(one, -1)), 0L)
  expect_identical(length(tail(one, -1)), 0L)

  x <- as.parttime(c(NA, "2019", NA))
  expect_identical(is.na(head(x, 2)), c(TRUE, FALSE))
  expect_identical(is.na(tail(x, 2)), c(FALSE, TRUE))
})

test_that("rev() reverses", {
  x <- as.parttime(c("2019", "2020-02", "2021-03-04"))
  expect_identical(rev(x), x[3:1])
  expect_identical(unname(rev(x)[, "year"]), c(2021, 2020, 2019))
  expect_identical(rev(as.parttime(character(0))), as.parttime(character(0)))
  expect_identical(rev(x[1]), x[1])
})

test_that("a field is read with matrix-style indexing", {
  x <- as.parttime(c("2019", "2020-02", "2021-03-04"))
  expect_identical(unname(x[, "month"]), c(NA, 2, 3))
  expect_identical(unname(x[2:3, "month"]), c(2, 3))
  expect_identical(unname(x[-1, "day"]), c(NA, 4))
  expect_identical(unname(x[c(TRUE, FALSE, TRUE), "year"]), c(2019, 2021))
  expect_identical(x[[3, "day"]], 4)
  expect_identical(
    unname(x[, c("year", "month")]),
    cbind(c(2019, 2020, 2021), c(NA, 2, 3))
  )
  expect_identical(dim(x[, "month", drop = FALSE]), c(3L, 1L))
})

test_that("the extracting methods take no `value` argument", {
  expect_identical(names(formals(`[[.partial_time`)), c("x", "i", "j", "..."))
  expect_identical(names(formals(`[.partial_time`)), c("x", "i", "j", "..."))
})
