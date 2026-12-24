# The `tz` of an imputation takes a time zone name: each value takes the
# offset that the zone has at its imputed local date-time.  The cases of
# issue 63 and PR 92 (by M-Colley), and the changes of clocks around them.

tzhour <- function(x) unname(vctrs::field(x, "pttm_mat")[, "tzhour"])
fields <- function(x) unname(vctrs::field(x, "pttm_mat"))

test_that("the offsets of issue 63 come from the zone at each value", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c("2001-06-15", "2001-01-15", "2001-06-15", "2001-06-15", "2026-06-15"))
  zone <- c("America/New_York", "America/New_York", "Asia/Kathmandu", "Europe/Moscow", "Pacific/Apia")
  out <- impute_time_mid(x, tz = zone)
  expect_identical(tzhour(out), c(-4, -5, 5.75, 4, 13))
  # the clock is the one imputed, at the zone's offset
  expect_identical(fields(out)[1, ], c(2001, 6, 15, 12, 0, 0, -4))
  # a zone name for all values
  expect_identical(tzhour(impute_time_mid(x[1:2], tz = "America/New_York")), c(-4, -5))
})

test_that("historical changes of a zone come out as they were", {
  withr::local_options(parttime.assume_tz_offset = NA)
  # Kathmandu moved from +05:30 to +05:45 in 1986; Moscow kept summer time to
  # 2010; Apia crossed the date line at the end of 2011
  expect_identical(tzhour(impute_time_mid(as.parttime(c("1985-06-15", "1986-06-15")), tz = "Asia/Kathmandu")), c(5.5, 5.75))
  expect_identical(tzhour(impute_time_mid(as.parttime(c("2001-01-15", "2001-06-15", "2026-06-15")), tz = "Europe/Moscow")), c(3, 4, 3))
  expect_identical(tzhour(impute_time_mid(as.parttime(c("2001-06-15", "2026-06-15")), tz = "Pacific/Apia")), c(-11, 13))
  # New York kept local mean time, -04:56:02, until 18 November 1883; the
  # offset is read to the minute
  expect_identical(
    tzhour(impute_time_mid(as.parttime(c("1883-06-15", "1884-06-15")), tz = "America/New_York")),
    c(-(4 + 56 / 60), -5)
  )
})

test_that("a local time the zone skips takes the offset after the change", {
  withr::local_options(parttime.assume_tz_offset = NA)
  # New York put its clocks from 02:00 to 03:00 on 14 March 2021
  x <- as.parttime(c("2021-03-14T01:59:59", "2021-03-14T02:30", "2021-03-14T03:00:00"))
  out <- impute_time_min(x, tz = "America/New_York")
  expect_identical(fields(out)[2, ], c(2021, 3, 14, 2, 30, 0, -4))
  expect_identical(tzhour(out), c(-5, -4, -4))
})

test_that("a local time the zone shows twice has no offset", {
  withr::local_options(parttime.assume_tz_offset = NA)
  # New York put its clocks from 02:00 back to 01:00 on 7 November 2021
  x <- as.parttime(c("2021-11-07T00:59:59", "2021-11-07T01:00", "2021-11-07T01:30", "2021-11-07T02:00:00"))
  out <- impute_time_min(x, tz = "America/New_York")
  expect_identical(tzhour(out), c(-4, NA, NA, -5))
  expect_identical(fields(out)[3, 1:6], c(2021, 11, 7, 1, 30, 0))
})

test_that("the minimum and the maximum of a day of change see either offset", {
  withr::local_options(parttime.assume_tz_offset = NA)
  expect_identical(tzhour(impute_time_min(as.parttime("2020-03-08"), tz = "America/New_York")), -5)
  expect_identical(tzhour(impute_time_max(as.parttime("2020-03-08"), tz = "America/New_York")), -4)
  # the day is fitted to the month before the zone is read
  expect_identical(tzhour(impute_time_max(as.parttime("2020-02"), tz = "America/New_York")), -5)
})

test_that("names, offsets and NA mix in one tz", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c("2001-06-15", "2001-06-15", "2001-06-15", "2001-06-15", "2001-06-15T10:00:00+02:00", NA))
  out <- impute_time_mid(x, tz = c("America/New_York", "+0530", NA, "UTC", "America/New_York", "Asia/Kathmandu"))
  expect_identical(tzhour(out), c(-4, 5.5, NA, 0, 2, NA))
  # numbers of minutes, as before
  expect_identical(tzhour(impute_time_mid(x[1:2], tz = c(-240, 345))), c(-4, 5.75))
})

test_that("sub-hour offsets keep their minutes", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime("2001-06-15")
  expect_identical(tzhour(impute_time_mid(x, tz = "+0530")), 5.5)
  expect_identical(tzhour(impute_time_mid(x, tz = "-0430")), -4.5)
  expect_identical(tzhour(impute_time_mid(x, tz = "+0545")), 5.75)
  expect_identical(tzhour(impute_time_mid(x, tz = "Asia/Kolkata")), 5.5)
  expect_identical(tzhour(impute_time_mid(x, tz = "Australia/Eucla")), 8.75)
})

test_that("no values, and values left incomplete, take no offset", {
  withr::local_options(parttime.assume_tz_offset = NA)
  expect_identical(length(impute_time_mid(as.parttime(character(0)), tz = "America/New_York")), 0L)
  expect_identical(tzhour(impute_date_mid(as.parttime("2001-06"), tz = "America/New_York")), NA_real_)
  expect_identical(tzhour(impute_time_mid(as.parttime(NA), tz = "America/New_York")), NA_real_)
})

test_that("an unknown name, or a tz of the wrong length, is an error", {
  for (f in list(impute_time_min, impute_time_max, impute_time_mid, impute_date_min)) {
    expect_error(f(parttime(2001), tz = "America/New_Yrok"), "\"America/New_Yrok\", which is neither an offset", class = "parttime_invalid_argument")
  }
  expect_error(impute_time(parttime(2001), "2000-01-01", tz = "bogus"), class = "parttime_invalid_argument")
  expect_error(impute_time_mid(as.parttime(character(0)), tz = "bogus"), class = "parttime_invalid_argument")
  expect_error(impute_time_mid(parttime(c(2001, 2002, 2003)), tz = c("UTC", "UTC")), "one for each of the 3 values", class = "parttime_invalid_argument")
  expect_error(impute_time_mid(parttime(2001), tz = character(0)), class = "parttime_invalid_argument")
})

test_that("the matrix method reads a zone for each row", {
  withr::local_options(parttime.assume_tz_offset = NA)
  mat <- vctrs::field(as.parttime(c("2001-01-15", "2001-06-15")), "pttm_mat")
  expect_identical(unname(impute_time(mat, time = time_mid(), tz = "America/New_York")[, "tzhour"]), c(-5, -4))
  expect_identical(unname(impute_time_min(mat, tz = "America/New_York")[, "tzhour"]), c(-5, -4))
})

test_that("bounds and up_to work with a zone", {
  withr::local_options(parttime.assume_tz_offset = NA)
  # 10:00 UTC on 11 June is 06:00 in New York
  out <- impute_time_min(as.parttime("2001-06"), tz = "America/New_York", not_before = as.POSIXct("2001-06-11 10:00", tz = "UTC"))
  expect_identical(fields(out)[1, ], c(2001, 6, 11, 6, 0, 0, -4))
  expect_identical(as.numeric(as.POSIXct(out)), as.numeric(as.POSIXct("2001-06-11 10:00", tz = "UTC")))
  # a bound across the change takes the offset of the time it gives
  out <- impute_time_max(as.parttime("2021-03"), tz = "America/New_York", not_after = as.POSIXct("2021-03-10 12:00", tz = "UTC"))
  expect_identical(fields(out)[1, ], c(2021, 3, 10, 7, 0, 0, -5))
  out <- impute_time_min(as.parttime("2021-03"), tz = "America/New_York", not_before = as.Date("2021-03-20"))
  expect_identical(fields(out)[1, ], c(2021, 3, 20, 0, 0, 0, -4))
  # a not_before later than not_after, as instants on the zone's clock
  expect_error(
    impute_time_mid(as.parttime("2021-03"), tz = "America/New_York",
                    not_before = as.POSIXct("2021-03-10 12:00", tz = "UTC"),
                    not_after = as.POSIXct("2021-03-10 11:00", tz = "UTC")),
    class = "parttime_invalid_argument"
  )
  # up_to leaves a value NA, with no offset
  out <- impute_time_mid(as.parttime(c("2001-06", "2001")), tz = "America/New_York", up_to = "day")
  expect_identical(tzhour(out), c(-4, NA))
})

test_that("the option parttime.assume_tz_offset still refuses a zone name", {
  withr::local_options(parttime.assume_tz_offset = "America/New_York")
  expect_error(as.parttime("2001-06-15T10:00"), "A time zone name is supported only by the `tz` of the imputation functions", class = "parttime_invalid_argument")
})
