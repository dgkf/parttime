ymdhms <- function(x) unname(vctrs::field(x, "pttm_mat")[, 1:6, drop = FALSE])

test_that("mid is the time nearest the middle of the timespan", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2019", "2019-02", "2020-02", "2019-04", "2019-03-04", "2019-03-04T10", "2019-03-04T10:30", NA))
  expect_identical(
    ymdhms(impute_time_mid(x)),
    rbind(
      c(2019, 7, 2, 12, 0, 0), c(2019, 2, 15, 0, 0, 0), c(2020, 2, 15, 12, 0, 0),
      c(2019, 4, 16, 0, 0, 0), c(2019, 3, 4, 12, 0, 0), c(2019, 3, 4, 10, 30, 0),
      c(2019, 3, 4, 10, 30, 30), rep(NA, 6)
    )
  )
  expect_identical(ymdhms(impute_date_mid(x[1:2])), rbind(c(2019, 7, 2, NA, NA, NA), c(2019, 2, 15, NA, NA, NA)))
  # a known field after an unknown one is kept
  expect_identical(ymdhms(impute_time_mid(parttime(2019, 3, 1, 10, NA, 15))), rbind(c(2019, 3, 1, 10, 29, 15)))
  expect_identical(ymdhms(impute_time_mid(parttime(2019, NA, 31))), rbind(c(2019, 7, 31, 0, 0, 0)))
})

test_that("mid of an unknown year is taken within the year 0000", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(ymdhms(with_placeholder_year(impute_time_mid(parttime(NA, 3)))), rbind(c(0, 3, 16, 12, 0, 0)))
  expect_identical(ymdhms(with_placeholder_year(impute_time_mid(parttime(NA, 2, 29)))), rbind(c(0, 2, 29, 12, 0, 0)))
})

test_that("ties go to the earlier time", {
  known <- c(year = 2019, month = 3, day = 4, hour = NA, min = 0, sec = 0)
  target <- c(year = 2019, month = 3, day = 4, hour = 11, min = 30, sec = 0)
  expect_identical(unname(nearest_to(known, target, NULL, NULL)), c(2019, 3, 4, 11, 0, 0))
  target[["sec"]] <- 0.5
  expect_identical(unname(nearest_to(known, target, NULL, NULL)), c(2019, 3, 4, 12, 0, 0))
})

test_that("bounds move the middle into them where the value allows", {
  withr::local_options(parttime.assume_tz_offset = 0)
  y <- as.parttime("2019")
  expect_identical(ymdhms(impute_time_mid(y, not_before = as.Date("2019-09-01"))), rbind(c(2019, 9, 1, 0, 0, 0)))
  expect_identical(ymdhms(impute_time_mid(y, not_after = as.Date("2019-03-01"))), rbind(c(2019, 3, 1, 23, 59, 59)))
  # the middle already within the bounds is kept
  expect_identical(
    ymdhms(impute_time_mid(y, not_before = as.Date("2019-03-01"), not_after = as.Date("2019-09-01"))),
    rbind(c(2019, 7, 2, 12, 0, 0))
  )
  # bounds outside the value are set aside
  expect_identical(ymdhms(impute_time_mid(y, not_before = as.Date("2021-03-01"))), rbind(c(2019, 7, 2, 12, 0, 0)))
  # a bound gives an unknown year
  expect_identical(ymdhms(impute_time_mid(parttime(NA, 3, 1), not_before = as.Date("2020-02-10"))), rbind(c(2020, 3, 1, 0, 0, 0)))
  # the nearest time the known fields allow within the bounds
  expect_identical(
    ymdhms(impute_time_mid(parttime(2019, NA, 31), not_before = as.Date("2019-08-15"))),
    rbind(c(2019, 8, 31, 0, 0, 0))
  )
})
