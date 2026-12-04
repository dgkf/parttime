test_that("impute_time_min populates fields with minimum appropriate data", {
  expect_equal(impute_time_min(NA), as.parttime(NA))

  expect_equal(impute_time_min("2022")[, "year"], 2022L)

  expect_equal(impute_time_min("2022-02")[, "month"], 2L)
  expect_equal(impute_time_min("2022")[, "month"], 1L)

  expect_equal(impute_time_min("2022-02")[, "day"], 1L)
  expect_equal(impute_time_min("2022-02-15")[, "day"], 15L)

  expect_equal(impute_time_min("2022-02-15")[, "hour"], 0L)
  expect_equal(impute_time_min("2022-02-15 03")[, "hour"], 3L)

  expect_equal(impute_time_min("2022-02-15 03")[, "min"], 0L)
  expect_equal(impute_time_min("2022-02-15 03:04")[, "min"], 4L)

  expect_equal(impute_time_min("2022-02-15 03:04")[, "sec"], 0L)
  expect_equal(impute_time_min("2022-02-15 03:04:05")[, "sec"], 5L)
  expect_equal(impute_time_min("2022-02-15 03:04:05.678")[, "sec"], 5.678)
})

test_that("impute_time_* operates on vectors of partial_time", {
  expect_equal(unname(impute_time_min(c("2022", "2022-02-02"))[, "day"]), c(1, 2))
  expect_equal(unname(impute_time_min(c(NA, "2022-02-02"))[, "day"]), c(NA, 2))

  expect_equal(unname(impute_time_max(c("2022", "2022-02-02"))[, "day"]), c(31, 2))
  expect_equal(unname(impute_time_max(c("2022", NA))[, "day"]), c(31, NA))
})

test_that("impute_time_max populates fields with maximum appropriate data", {
  expect_equal(impute_time_max(NA), as.parttime(NA))

  expect_equal(impute_time_max("2022")[, "year"], 2022L)

  expect_equal(impute_time_max("2022-02")[, "month"], 2L)
  expect_equal(impute_time_max("2022")[, "month"], 12L)

  expect_equal(impute_time_max("2024-01")[, "day"], 31L)
  expect_equal(impute_time_max("2022-02-15")[, "day"], 15L)

  expect_equal(impute_time_max("2022-02-15")[, "hour"], 23L)
  expect_equal(impute_time_max("2022-02-15 03")[, "hour"], 3L)

  expect_equal(impute_time_max("2022-02-15 03")[, "min"], 59L)
  expect_equal(impute_time_max("2022-02-15 03:04")[, "min"], 4L)

  expect_equal(impute_time_max("2022-02-15 03:04")[, "sec"], 59L)
  expect_equal(impute_time_max("2022-02-15 03:04:05")[, "sec"], 5L)
})

test_that("impute_time_max considers month length and leap year month lengths", {
  expect_equal(impute_time_max("2022-02")[, "day"], 28L)
  expect_equal(impute_time_max("2024-02")[, "day"], 29L)
  expect_equal(impute_time_max("2024-01")[, "day"], 31L)
  expect_equal(impute_time_max("2024-04")[, "day"], 30L)
})

test_that("impute_* with resolution only imputes desired fields", {
  expect_equal(impute_time_min("2022", res = "day")[, "month"], 1)
  expect_equal(impute_time_min("2022", res = "day")[, "day"], 1)
  expect_equal(impute_time_min("2022", res = "day")[, "hour"], NA_real_)

  expect_equal(impute_time_min("2022", res = "min")[, "hour"], 0)
  expect_equal(impute_time_min("2022", res = "min")[, "min"], 0)
  expect_equal(impute_time_min("2022", res = "min")[, "sec"], NA_real_)

  expect_equal(impute_time_max("2022", res = "day")[, "month"], 12)
  expect_equal(impute_time_max("2022", res = "day")[, "day"], 31)
  expect_equal(impute_time_max("2022", res = "day")[, "hour"], NA_real_)

  expect_equal(impute_time_max("2022", res = "min")[, "hour"], 23)
  expect_equal(impute_time_max("2022", res = "min")[, "min"], 59)
  expect_equal(impute_time_max("2022", res = "min")[, "sec"], NA_real_)
})

test_that("impute_time_max imputes a whole second", {
  withr::local_options(parttime.assume_tz_offset = 0)

  # 23:59:59 is the last second of a day.  No value here recorded a fraction of
  # a second, so none may appear in the result.
  x <- impute_time_max(as.parttime(c("2015-04-13", "2015-04-13T10", "2015-04-13T10:30", "2015")))
  expect_equal(
    unname(vctrs::field(x, "pttm_mat")[, c("hour", "min", "sec")]),
    rbind(c(23, 59, 59), c(10, 59, 59), c(10, 30, 59), c(23, 59, 59))
  )
  expect_equal(impute_time_max("2015", res = "sec")[, "sec"], 59)

  # a second that was recorded is kept as recorded, fraction included
  expect_equal(impute_time_max("2015-04-13T10:30:15")[, "sec"], 15)
  expect_equal(impute_time_max("2015-04-13T10:30:15.5")[, "sec"], 15.5)
  expect_equal(impute_time_max("2015-04-13T10:30:59.999")[, "sec"], 59.999)

  # the date fields and the offset are imputed as they were
  expect_equal(
    unname(vctrs::field(x, "pttm_mat")[4, c("year", "month", "day", "tzhour")]),
    c(2015, 12, 31, 0)
  )
  expect_equal(impute_date_max("2015")[, "day"], 31)
  expect_equal(impute_date_max("2015")[, "sec"], NA_real_)
})

test_that("impute_time_max handles missing and empty input", {
  withr::local_options(parttime.assume_tz_offset = 0)

  x <- impute_time_max(as.parttime(c(NA, "2015-04-13")))
  expect_equal(unname(vctrs::field(x, "pttm_mat")[, "sec"]), c(NA, 59))
  expect_equal(length(impute_time_max(as.parttime(character(0)))), 0L)
})

test_that("comparison bounds do not come from the imputed maximum", {
  withr::local_options(parttime.assume_tz_offset = 0)

  # A day is compared as the span up to, not including, the next midnight, so
  # an instant in its last second after 23:59:59.000 is still inside it.
  day <- as.parttime("2015-04-13")
  expect_true(possibly(day > as.parttime("2015-04-13T23:59:59.9995")))
  expect_false(definitely(day < as.parttime("2015-04-13T23:59:59.9995")))
  expect_true(definitely(day < as.parttime("2015-04-14T00:00:00")))
  expect_true(definitely(as.parttime("2015-04-13T10:30") < as.parttime("2015-04-13T10:31:00")))
})
