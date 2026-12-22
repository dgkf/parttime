ymdhms <- function(x) unname(vctrs::field(x, "pttm_mat")[, 1:6, drop = FALSE])
utc <- function(text) as.POSIXct(text, tz = "UTC")

test_that("not_before moves the earliest imputation to the bound where the value allows", {
  withr::local_options(parttime.assume_tz_offset = 0)
  nov <- as.parttime("2020-11")
  expect_identical(ymdhms(impute_time_min(nov, not_before = utc("2020-11-11 10:00"))), rbind(c(2020, 11, 11, 10, 0, 0)))
  # a bound past every time of the value is set aside
  expect_identical(ymdhms(impute_time_min(nov, not_before = as.Date("2020-12-06"))), rbind(c(2020, 11, 1, 0, 0, 0)))
  # a bound before every time of the value changes nothing
  expect_identical(ymdhms(impute_time_min(nov, not_before = as.Date("2020-10-06"))), rbind(c(2020, 11, 1, 0, 0, 0)))
  # a fraction of a second in the bound is kept where the second is unknown
  expect_identical(
    ymdhms(impute_time_min(as.parttime("2020-11-30T23"), not_before = utc("2020-11-30 23:30:15.5"))),
    rbind(c(2020, 11, 30, 23, 30, 15.5))
  )
  # a known field is never changed: the 31st after 15 April is 31 May
  expect_identical(ymdhms(impute_time_min(parttime(2020, NA, 31), not_before = as.Date("2020-04-15"))), rbind(c(2020, 5, 31, 0, 0, 0)))
})

test_that("not_after moves the latest imputation to the bound where the value allows", {
  withr::local_options(parttime.assume_tz_offset = 0)
  nov <- as.parttime("2020-11")
  expect_identical(ymdhms(impute_time_max(nov, not_after = as.Date("2020-11-11"))), rbind(c(2020, 11, 11, 23, 59, 59)))
  expect_identical(ymdhms(impute_time_max(nov, not_after = utc("2020-11-11 10:00:30"))), rbind(c(2020, 11, 11, 10, 0, 30)))
  expect_identical(ymdhms(impute_time_max(nov, not_after = as.Date("2020-10-01"))), rbind(c(2020, 11, 30, 23, 59, 59)))
  # 29 February of an unknown year: the latest leap year not after the bound
  expect_identical(ymdhms(impute_time_max(parttime(NA, 2, 29), not_after = as.Date("2021-01-01"))), rbind(c(2020, 2, 29, 23, 59, 59)))
})

test_that("a bound gives an unknown year", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(ymdhms(impute_time_min(parttime(NA, 3, 1), not_before = as.Date("2020-02-10"))), rbind(c(2020, 3, 1, 0, 0, 0)))
  expect_identical(ymdhms(impute_time_min(parttime(NA, 3, 1), not_before = as.Date("2020-03-10"))), rbind(c(2021, 3, 1, 0, 0, 0)))
  expect_identical(ymdhms(impute_time_max(parttime(NA, 3), not_after = as.Date("2020-02-10"))), rbind(c(2019, 3, 31, 23, 59, 59)))
})

test_that("bounds keep the resolution of impute_date_*()", {
  withr::local_options(parttime.assume_tz_offset = 0)
  nov <- as.parttime("2020-11")
  expect_identical(ymdhms(impute_date_min(nov, not_before = utc("2020-11-11 10:00"))), rbind(c(2020, 11, 11, NA, NA, NA)))
  expect_identical(ymdhms(impute_date_max(nov, not_after = as.Date("2020-11-11"))), rbind(c(2020, 11, 11, NA, NA, NA)))
})

test_that("bounds recycle, and NA is no bound", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2020-11", "2020", NA))
  out <- impute_time_min(x, not_before = as.Date(c("2020-11-11", NA, "2020-01-01")))
  expect_identical(ymdhms(out), rbind(c(2020, 11, 11, 0, 0, 0), c(2020, 1, 1, 0, 0, 0), rep(NA, 6)))
  out <- impute_time_min(x[1:2], not_before = as.Date("2020-11-11"))
  expect_identical(ymdhms(out), rbind(c(2020, 11, 11, 0, 0, 0), c(2020, 11, 11, 0, 0, 0)))
  expect_identical(ymdhms(impute_time_min(x[1], not_before = NA)), rbind(c(2020, 11, 1, 0, 0, 0)))
  expect_identical(
    ymdhms(impute_time_min(x[1], not_before = parttime(2020, 11, 20, 0, 0, 0, tzhour = 0))),
    rbind(c(2020, 11, 20, 0, 0, 0))
  )
})

test_that("a bound with an offset is met at the offset of the result", {
  withr::local_options(parttime.assume_tz_offset = NA)
  # an unknown offset is imputed as +14:00 for the minimum, and 10:00 UTC is
  # 00:00 on the 12th there
  out <- impute_time_min(as.parttime("2020-11"), not_before = utc("2020-11-11 10:00"))
  expect_identical(unname(vctrs::field(out, "pttm_mat")[1, ]), c(2020, 11, 12, 0, 0, 0, 14))
  expect_identical(as.numeric(as.POSIXct(out)), as.numeric(utc("2020-11-11 10:00")))
  # a recorded offset is kept, and 00:30 UTC is 05:30 at +05:00
  out <- impute_time_min(as.parttime("2020-11-11T05+05:00"), not_before = utc("2020-11-11 00:30"))
  expect_identical(unname(vctrs::field(out, "pttm_mat")[1, ]), c(2020, 11, 11, 5, 30, 0, 5))
  # a Date is a clock time at the offset of the result
  out <- impute_time_min(as.parttime("2020-11"), not_before = as.Date("2020-11-11"))
  expect_identical(unname(vctrs::field(out, "pttm_mat")[1, ]), c(2020, 11, 11, 0, 0, 0, 14))
})

test_that("a bound must be a complete time", {
  x <- as.parttime("2020-11")
  expect_error(impute_time_min(x, not_before = "2020-11-11"), "it is character", class = "parttime_invalid_argument")
  expect_error(impute_time_min(x, not_before = as.parttime("2020-11-11")), "element 1 is not known to the second", class = "parttime_invalid_argument")
  expect_error(impute_time_max(x, not_after = 2020), class = "parttime_invalid_argument")
  expect_error(
    impute_time_min(as.parttime(c("2020", "2021", "2022")), not_before = as.Date(c("2020-01-01", "2020-01-02"))),
    "it has 2 values for 3 to impute", class = "parttime_invalid_argument"
  )
  # the bounds belong to their own direction
  expect_error(impute_time_min(x, not_after = as.Date("2020-01-01")), "`not_after` is a bound of", class = "parttime_invalid_argument")
  expect_error(impute_date_max(x, not_before = as.Date("2020-01-01")), "`not_before` is a bound of", class = "parttime_invalid_argument")
})

test_that("the matrix method takes bounds too", {
  withr::local_options(parttime.assume_tz_offset = 0)
  m <- vctrs::field(as.parttime("2020-11"), "pttm_mat")
  out <- impute_time_min(m, not_before = as.Date("2020-11-11"))
  expect_identical(unname(out[1, 1:6]), c(2020, 11, 11, 0, 0, 0))
})
