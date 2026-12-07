# Text written without an offset is read as UTC, the package default, whatever
# an earlier test file left in the option.
withr::local_options(parttime.assume_tz_offset = NULL)

fields <- function(x) unname(vctrs::field(x, "pttm_mat"))

rep_cases <- list(
  list(2),
  list(times = 2),
  list(times = 0),
  list(times = 1),
  list(times = c(2, 0, 3)),
  list(each = 2),
  list(each = 0),
  list(each = 2, times = 3),
  list(each = 2, times = c(1, 2, 3, 1, 2, 3)),
  list(length.out = 5),
  list(length.out = 2),
  list(length.out = 0),
  list(times = 2, length.out = 4),
  list(each = 2, length.out = 5)
)

test_that("rep() repeats as base R does for the index vector", {
  x <- as.parttime(c("2019", "2020-02", "2021-03-04T05:06:07+02:00"))
  for (args in rep_cases) {
    index <- do.call(rep, c(list(seq_along(x)), args))
    out <- do.call(rep, c(list(x), args))
    expect_s3_class(out, "partial_time")
    expect_identical(out, x[index], info = deparse(args))
    # read from the fields directly, so that the check does not rest on `[`
    expect_identical(
      fields(out),
      fields(x)[index, , drop = FALSE],
      info = deparse(args)
    )
  }
})

test_that("rep(x, 2) repeats the whole vector, not each element", {
  x <- as.parttime(c("2019", "2020"))
  expect_identical(fields(rep(x, 2))[, 1], c(2019, 2020, 2019, 2020))
  expect_identical(fields(rep(x, each = 2))[, 1], c(2019, 2019, 2020, 2020))
  expect_identical(fields(rep(x, times = c(1, 3)))[, 1], c(2019, 2020, 2020, 2020))
  expect_identical(fields(rep(x, length.out = 3))[, 1], c(2019, 2020, 2019))
})

test_that("rep() of one element", {
  x <- as.parttime("2019-05")
  for (args in list(list(3), list(times = 3), list(each = 3), list(length.out = 3))) {
    out <- do.call(rep, c(list(x), args))
    expect_identical(out, x[c(1L, 1L, 1L)], info = deparse(args))
    expect_identical(fields(out)[, 1:2], cbind(rep(2019, 3), rep(5, 3)))
  }
  expect_identical(rep(x, 1), x)
  expect_identical(length(rep(x, 0)), 0L)
})

test_that("rep() of an empty vector", {
  x <- as.parttime(character(0))
  for (args in list(list(2), list(times = 2), list(each = 2), list(length.out = 0))) {
    out <- do.call(rep, c(list(x), args))
    expect_s3_class(out, "partial_time")
    expect_identical(length(out), 0L, info = deparse(args))
  }

  # base R fills an empty vector up to `length.out` with missing values
  expect_identical(rep(integer(0), length.out = 2), c(NA_integer_, NA_integer_))
  out <- rep(x, length.out = 2)
  expect_identical(length(out), 2L)
  expect_identical(is.na(out), c(TRUE, TRUE))
})

test_that("rep() keeps a missing value", {
  x <- as.parttime(c("2019", NA))
  expect_identical(is.na(rep(x, 2)), c(FALSE, TRUE, FALSE, TRUE))
  expect_identical(is.na(rep(x, each = 2)), c(FALSE, FALSE, TRUE, TRUE))
})

test_that("rep() refuses arguments base R refuses", {
  x <- as.parttime(c("2019", "2020"))
  expect_error(rep(x, times = -1), "invalid 'times' argument")
  expect_error(rep(x, times = c(1, 2, 3)), "invalid 'times' argument")
})
