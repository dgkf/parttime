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

test_that("an unknown year imputed with its placeholder warns once per call, with the count", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- c(parttime(NA, 3, 1), parttime(NA, 4), parttime(2020, 5), parttime(NA, NA, NA, 10), as.parttime(NA))
  expect_warning(impute_time_min(x), "^3 values were imputed with an unknown year", class = "parttime_impute_unknown_year")
  expect_warning(impute_date_max(x[1]), "^1 value was imputed with an unknown year", class = "parttime_impute_unknown_year")
  expect_warning(impute_time_mid(x[2]), class = "parttime_impute_unknown_year")
  w <- testthat::capture_warnings(impute_time_min(x))
  expect_length(w, 1L)
  # a known year, a missing value, impute_time() and up_to give no warning
  expect_no_warning(impute_time_min(x[c(3, 5)]))
  expect_no_warning(impute_time(x, "2000-01-01T00:00:00"))
  expect_no_warning(impute_date(x, year = 2000))
  expect_no_warning(impute_time_min(x, up_to = "month"))
  # a bound that supplies the year gives no warning, one that does not does
  expect_no_warning(impute_time_min(x[1], not_before = as.Date("2020-02-10")))
  expect_no_warning(impute_time_max(x[1], not_after = as.Date("2020-02-10")))
  expect_no_warning(impute_time_mid(x[2], not_before = as.Date("2020-02-10")))
  expect_warning(impute_time_min(x[1:2], not_before = as.Date(c("2020-02-10", NA))), "^1 value was", class = "parttime_impute_unknown_year")
  # not_after supplies the year of the middle too
  expect_no_warning(impute_time_mid(x[2], not_after = as.Date("2020-02-10")))
  # the placeholder is still given
  expect_identical(
    unname(vctrs::field(suppressWarnings(impute_time_min(x[1])), "pttm_mat")[1, 1:3]),
    c(0, 3, 1)
  )
})

test_that("parttime.as_error raises the unknown year as an error of the same class", {
  withr::local_options(parttime.as_error = "parttime_impute_unknown_year")
  expect_error(impute_date_min(parttime(NA, 3, 1)), "^1 value was imputed", class = "parttime_impute_unknown_year")
  withr::local_options(parttime.as_error = character(0))
  expect_warning(impute_date_min(parttime(NA, 3, 1)), class = "parttime_impute_unknown_year")
})

test_that("a parttime.as_error that names anything else fails, warning or not", {
  for (bad in list("something_else", c("parttime_impossible_date", "typo"), TRUE, NA_character_, 1)) {
    withr::local_options(parttime.as_error = bad)
    # nothing here would warn
    expect_error(impute_date_min(parttime(2020, 3, 1)), "`parttime.as_error` must be a character vector", class = "parttime_invalid_argument")
    expect_error(impute_time(parttime(2020), "2020-01-01"), class = "parttime_invalid_argument")
    expect_error(impute_time_mid(parttime(2020)), class = "parttime_invalid_argument")
    expect_error(as.parttime("2020-03-01"), class = "parttime_invalid_argument")
    expect_error(as.timespan("2020-03-01"), class = "parttime_invalid_argument")
  }
  withr::local_options(parttime.as_error = c("parttime_impossible_date", "typo"))
  expect_error(as.parttime("2020"), "it names \"typo\"", class = "parttime_invalid_argument")
})

test_that("a bound that is not finite is an error", {
  x <- parttime(2020)
  expect_error(impute_time_min(x, not_before = as.Date(Inf)), "is not finite", class = "parttime_invalid_argument")
  expect_error(impute_time_max(x, not_after = as.POSIXct(-Inf, tz = "UTC")), "is not finite", class = "parttime_invalid_argument")
})

test_that("an unknown field before a known one steps to the nearest it allows", {
  withr::local_options(parttime.assume_tz_offset = NA)
  mid_month <- parttime(2001, NA, 15, tzhour = NA)
  # the 15th on or after 20 March is 15 April, and on or before 10 March is
  # 15 February
  expect_identical(ymdhms(impute_time_min(mid_month, tz = 0, not_before = as.Date("2001-03-20"))), rbind(c(2001, 4, 15, 0, 0, 0)))
  expect_identical(ymdhms(impute_time_max(mid_month, tz = 0, not_after = as.Date("2001-03-10"))), rbind(c(2001, 2, 15, 23, 59, 59)))
  # no 15th of 2001 is after 20 December or before 10 January: the bound is
  # set aside
  expect_identical(ymdhms(impute_time_min(mid_month, tz = 0, not_before = as.Date("2001-12-20"))), rbind(c(2001, 1, 15, 0, 0, 0)))
  expect_identical(ymdhms(impute_time_max(mid_month, tz = 0, not_after = as.Date("2001-01-10"))), rbind(c(2001, 12, 15, 23, 59, 59)))
  # an unknown hour before a known minute
  half_past <- parttime(2001, 6, 15, NA, 30, tzhour = NA)
  expect_identical(ymdhms(impute_time_min(half_past, tz = 0, not_before = utc("2001-06-15 10:40"))), rbind(c(2001, 6, 15, 11, 30, 0)))
  expect_identical(ymdhms(impute_time_max(half_past, tz = 0, not_after = utc("2001-06-15 10:20"))), rbind(c(2001, 6, 15, 9, 30, 59)))
  # an unknown day before a known hour, and an unknown minute before a known
  # second
  ten <- parttime(2001, 6, NA, 10, tzhour = NA)
  expect_identical(ymdhms(impute_time_min(ten, tz = 0, not_before = utc("2001-06-15 12:00"))), rbind(c(2001, 6, 16, 10, 0, 0)))
  expect_identical(ymdhms(impute_time_max(ten, tz = 0, not_after = utc("2001-06-15 08:00"))), rbind(c(2001, 6, 14, 10, 59, 59)))
  half_minute <- parttime(2001, 6, 15, 10, NA, 30, tzhour = NA)
  expect_identical(ymdhms(impute_time_min(half_minute, tz = 0, not_before = utc("2001-06-15 10:20:40"))), rbind(c(2001, 6, 15, 10, 21, 30)))
  expect_identical(ymdhms(impute_time_max(half_minute, tz = 0, not_after = utc("2001-06-15 10:20:10"))), rbind(c(2001, 6, 15, 10, 19, 30)))
})
