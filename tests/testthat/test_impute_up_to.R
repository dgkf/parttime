ymdhms <- function(x) unname(vctrs::field(x, "pttm_mat")[, 1:6, drop = FALSE])

test_that("up_to imputes only from a field on and gives NA above it", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- c(parttime(2019, 3), parttime(2019), parttime(NA, 3, 4), parttime(2019, 3, 4, 10),
         as.parttime(NA))
  out <- impute_date_min(x, up_to = "day")
  expect_identical(
    ymdhms(out),
    rbind(c(2019, 3, 1, NA, NA, NA), rep(NA, 6), rep(NA, 6),
          c(2019, 3, 4, 10, NA, NA), rep(NA, 6))
  )
  expect_identical(is.na(out), c(FALSE, TRUE, TRUE, FALSE, TRUE))
  # the default imputes from the year on
  expect_identical(ymdhms(impute_date_min(x[2])), rbind(c(2019, 1, 1, NA, NA, NA)))
  expect_identical(
    ymdhms(impute_time_max(x, up_to = "month")),
    rbind(c(2019, 3, 31, 23, 59, 59), c(2019, 12, 31, 23, 59, 59), rep(NA, 6),
          c(2019, 3, 4, 10, 59, 59), rep(NA, 6))
  )
  expect_identical(
    ymdhms(impute_time_min(parttime(2019, 3, 4, 10), up_to = "minute")),
    rbind(c(2019, 3, 4, 10, 0, 0))
  )
  expect_identical(is.na(impute_time_min(parttime(2019, 3, 4), up_to = "second")), TRUE)
})

test_that("up_to applies to impute_time(), impute_date() and the matrix method", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- c(parttime(2019, 3), parttime(2019))
  expect_identical(is.na(impute_time(x, "2000-06-15T12:00:00", up_to = "day")), c(FALSE, TRUE))
  expect_identical(is.na(impute_date(x, "2000-06-15", up_to = "day")), c(FALSE, TRUE))
  expect_identical(is.na(impute_time_mid(x, up_to = "day")), c(FALSE, TRUE))
  m <- vctrs::field(x, "pttm_mat")
  out <- impute_time(m, "2000-06-15T12:00:00", up_to = "day")
  expect_identical(unname(out[, "year"]), c(2019, NA))
})

test_that("up_to must name a field", {
  x <- parttime(2019)
  for (bad in list("min", "sec", "tzhour", c("day", "month"), 3, NA_character_)) {
    expect_error(impute_time_min(x, up_to = bad), "`up_to` must be one of", class = "parttime_invalid_argument")
  }
  expect_error(impute_time(x, "2019-01-01", up_to = "days"), class = "parttime_invalid_argument")
})
