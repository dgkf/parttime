test_that("impute_time_min populates fields with minimum appropriate data", {
  # a missing value stays missing in every field, whatever offset is assumed
  expect_identical(is.na(impute_time_min(NA)), TRUE)
  expect_identical(
    unname(vctrs::field(impute_time_min(NA), "pttm_mat")[1, ]),
    rep(NA_real_, 7)
  )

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
  expect_identical(is.na(impute_time_max(NA)), TRUE)
  expect_identical(
    unname(vctrs::field(impute_time_max(NA), "pttm_mat")[1, ]),
    rep(NA_real_, 7)
  )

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

test_that("every resolution imputes up to its field and no further", {
  withr::local_options(parttime.assume_tz_offset = 0)
  dt <- c("year", "month", "day", "hour", "min", "sec")
  latest <- c(2022, 12, 31, 23, 59, 59)

  for (i in seq_along(datetime_parts)) {
    out <- impute_time_max("2022", res = datetime_parts[i])
    expect_identical(
      unname(vctrs::field(out, "pttm_mat")[1, dt]),
      replace(latest, seq_along(latest) > i, NA),
      info = datetime_parts[i]
    )
  }
  # the offset is the last field, so stopping there stops nowhere
  expect_identical(impute_time_max("2022", res = "tzhour"), impute_time_max("2022"))
  expect_identical(impute_time_max("2022", res = NULL), impute_time_max("2022"))
})

test_that("an unknown resolution is an error that lists the valid ones", {
  valid <- paste0(
    "`res` must be one of \"year\", \"month\", \"day\", \"hour\", \"min\", \"sec\" ",
    "and \"tzhour\", or NULL to impute every field"
  )
  week <- paste0(valid, "; it is \"week\".")

  expect_error(impute_time("2022", "2000-01-02T03:04:05", res = "week"), week, fixed = TRUE)
  expect_error(impute_time(as.parttime("2022"), day = 5, res = "week"), week, fixed = TRUE)
  expect_error(impute_date("2022", "2000-01-02", res = "week"), week, fixed = TRUE)
  expect_error(impute_time_min("2022", res = "week"), week, fixed = TRUE)
  expect_error(impute_time_mid("2022", res = "week"), week, fixed = TRUE)
  expect_error(impute_time_max("2022", res = "week"), week, fixed = TRUE)
  expect_error(impute_date_min("2022", res = "week"), week, fixed = TRUE)
  expect_error(impute_date_mid("2022", res = "week"), week, fixed = TRUE)
  expect_error(impute_date_max("2022", res = "week"), week, fixed = TRUE)
  expect_error(
    impute_time_min(as.POSIXct("2022-02-15 03:04:05", tz = "UTC"), res = "week"),
    week, fixed = TRUE
  )

  not_resolutions <- list(
    "days", "Day", "d", "minute", "second", "", NA_character_, NA, 3, TRUE,
    c("day", "hour"), character(0), list("day")
  )
  for (res in not_resolutions) {
    expect_error(impute_time_min("2022", res = res), valid, fixed = TRUE, info = deparse(res))
  }
})

imputed_fields <- function(x, time, ...) {
  unname(vctrs::field(impute_time(x, time, ...), "pttm_mat"))
}

test_that("a date-time given as the imputation time keeps its time of day and its offset", {
  # no offset is assumed, so that the values read from text have none
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c("2019", "2019-06-15", "2019-06-15T10:30:15+02:00", NA))

  # midnight is a time of day like any other
  midnight <- as.POSIXct("2000-03-04 00:00:00", tz = "UTC")
  at_midnight <- rbind(
    c(2019, 3, 4, 0, 0, 0, 0),
    c(2019, 6, 15, 0, 0, 0, 0),
    c(2019, 6, 15, 10, 30, 15, 2),
    c(NA, NA, NA, NA, NA, NA, NA)
  )
  expect_identical(imputed_fields(x, midnight), at_midnight)
  expect_identical(imputed_fields(x, as.POSIXlt(midnight)), at_midnight)
  expect_identical(imputed_fields(x, "2000-03-04T00:00:00Z"), at_midnight)

  # the offset is the date-time's own, where text without one would take `tz`
  expect_identical(
    imputed_fields(x, as.POSIXct("2000-03-04 00:00:00", tz = "Asia/Kolkata")),
    rbind(
      c(2019, 3, 4, 0, 0, 0, 5.5),
      c(2019, 6, 15, 0, 0, 0, 5.5),
      c(2019, 6, 15, 10, 30, 15, 2),
      c(NA, NA, NA, NA, NA, NA, NA)
    )
  )
  expect_identical(
    imputed_fields(x, as.POSIXct("2000-03-04 12:34:56.5", tz = "UTC")),
    rbind(
      c(2019, 3, 4, 12, 34, 56.5, 0),
      c(2019, 6, 15, 12, 34, 56.5, 0),
      c(2019, 6, 15, 10, 30, 15, 2),
      c(NA, NA, NA, NA, NA, NA, NA)
    )
  )

  # a resolution still stops the imputation at its field
  expect_identical(
    imputed_fields(x, midnight, res = "day"),
    rbind(
      c(2019, 3, 4, NA, NA, NA, NA),
      c(2019, 6, 15, NA, NA, NA, NA),
      c(2019, 6, 15, 10, 30, 15, 2),
      c(NA, NA, NA, NA, NA, NA, NA)
    )
  )
})

test_that("a Date given as the imputation time imputes the date alone", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c("2019", "2019-06-15", "2019-06-15T10:30:15+02:00", NA))
  expect_identical(
    imputed_fields(x, as.Date("2000-03-04")),
    rbind(
      c(2019, 3, 4, NA, NA, NA, NA),
      c(2019, 6, 15, NA, NA, NA, NA),
      c(2019, 6, 15, 10, 30, 15, 2),
      c(NA, NA, NA, NA, NA, NA, NA)
    )
  )
})

test_that("a date-time imputes the bounds of a comparison as it imputes a value", {
  withr::local_options(parttime.assume_tz_offset = NA)
  mat <- vctrs::field(as.parttime(c("2019", "2019-06-15T10:30:15+02:00")), "pttm_mat")
  expect_identical(
    unname(impute_time(mat, as.POSIXct("2000-03-04 00:00:00", tz = "Asia/Kolkata"))),
    rbind(c(2019, 3, 4, 0, 0, 0, 5.5), c(2019, 6, 15, 10, 30, 15, 2))
  )
})

test_that("an imputation time of a type that has no cast is an error", {
  expect_error(impute_time("2019", 2000), class = "vctrs_error_incompatible_type")
  expect_error(impute_time("2019", factor("2000")), class = "vctrs_error_incompatible_type")
})

test_that("imputing from a time handles missing, single and empty input", {
  withr::local_options(parttime.assume_tz_offset = 0)
  midnight <- as.POSIXct("2000-03-04 00:00:00", tz = "UTC")

  expect_identical(is.na(impute_time(as.parttime(NA), midnight)), TRUE)
  expect_identical(length(impute_time(as.parttime(character(0)), midnight)), 0L)
  expect_identical(
    imputed_fields(as.parttime("2019"), midnight),
    rbind(c(2019, 3, 4, 0, 0, 0, 0))
  )
  # a missing time imputes nothing
  expect_identical(
    imputed_fields(as.parttime("2019"), as.POSIXct(NA))[, 1:6],
    c(2019, NA, NA, NA, NA, NA)
  )
})

test_that("impute_time() validates field arguments in ...", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  x <- as.parttime("2019")

  expect_error(
    impute_time(x, month = 15),
    regexp = "Invalid imputation value for `month`: month 15 is not from 1 to 12.",
    fixed = TRUE,
    class = "parttime_invalid_field_value"
  )
  expect_error(
    impute_time(x, month = 2.5),
    regexp = "`month`",
    class = "parttime_invalid_field_value"
  )
  expect_error(
    impute_time(x, month = "03"),
    regexp = "`month`",
    class = "parttime_invalid_field_type"
  )
  expect_error(
    impute_time(x, hour = 25),
    regexp = "`hour`",
    class = "parttime_invalid_field_value"
  )
  expect_error(
    impute_time(x, sec = 75),
    regexp = "`sec`",
    class = "parttime_invalid_field_value"
  )
  expect_error(
    impute_time(x, tzhour = 99),
    regexp = "Invalid imputation value for `tzhour`: UTC offset +99:00 is outside -12:00 to +14:00.",
    fixed = TRUE,
    class = "parttime_invalid_field_value"
  )
  expect_error(
    impute_time(x, tzhour = Inf),
    regexp = "Invalid imputation value for `tzhour`: tzhour Inf is not a finite number.",
    fixed = TRUE,
    class = "parttime_invalid_field_value"
  )
  expect_error(
    impute_time(x, month = 2, day = 30),
    regexp = "Invalid imputation value for `day`: day 30 is past the end of its month.",
    fixed = TRUE,
    class = "parttime_invalid_field_value"
  )
  expect_error(
    impute_time(x, day = 40),
    regexp = "`day`",
    class = "parttime_invalid_field_value"
  )
  expect_error(
    impute_time(x, day = 1.5),
    regexp = "`day`",
    class = "parttime_invalid_field_value"
  )
})

test_that("impute_time.matrix() agrees with impute_time.partial_time()", {
  withr::local_options(parttime.assume_tz_offset = NULL)

  # Multi-row time
  x <- as.parttime(c("2019", "2020"))
  tm <- as.parttime(c("2000-01-01", "2000-06-15"))
  expect_identical(
    unname(impute_time(as.matrix(x), time = tm)),
    unname(as.matrix(impute_time(x, time = tm)))
  )

  # NA row stays NA
  x_na <- as.parttime(c("2019", NA))
  expect_identical(
    unname(impute_time(as.matrix(x_na), time = as.parttime("2000-06-15"))),
    unname(as.matrix(impute_time(x_na, time = as.parttime("2000-06-15"))))
  )

  # Month-end normalization in impute_time_max()
  feb <- as.parttime("2019-02")
  expect_identical(
    unname(impute_time_max(as.matrix(feb))),
    unname(as.matrix(impute_time_max(feb)))
  )

  # Resolution argument res
  y <- as.parttime("2019")
  full_tm <- as.parttime("2000-06-15T12:30:00")
  expect_identical(
    unname(impute_time(as.matrix(y), time = full_tm, res = "day")),
    unname(as.matrix(impute_time(y, time = full_tm, res = "day")))
  )
})

test_that("imputing a time keeps 29 February of an unknown year", {
  x <- parttime(year = NA, month = 2, day = 29)
  expect_identical(
    unname(vctrs::field(impute_time(x, hour = 10), "pttm_mat")[1, c("year", "month", "day", "hour")]),
    # the hour is withdrawn, as every field after an unknown one is
    c(NA, 2, 29, NA)
  )
  # a known year still bounds the day: 2021 has no 29 February
  y <- parttime(year = 2021, month = 2, day = NA)
  expect_identical(
    unname(vctrs::field(impute_time(y, day = 31), "pttm_mat")[1, "day"]),
    28
  )
})

test_that("min, max and mid imputation keep a recorded day", {
  ymd <- function(x) unname(vctrs::field(x, "pttm_mat")[, c("year", "month", "day")])
  leap <- parttime(NA, 2, 29)
  # the latest 29 February a four-digit year has
  expect_identical(ymd(with_placeholder_year(impute_date_max(leap))), c(9996, 2, 29))
  expect_identical(
    unname(vctrs::field(with_placeholder_year(impute_time_max(leap)), "pttm_mat")[1, 1:6]),
    c(9996, 2, 29, 23, 59, 59)
  )
  expect_identical(ymd(with_placeholder_year(impute_date_min(leap))), c(0, 2, 29))
  expect_identical(ymd(with_placeholder_year(impute_date_mid(leap))), c(0, 2, 29))

  # the 31st of an unknown month: mid moves from June to July, the month the
  # middle of a year (2 July) falls in
  day31 <- parttime(c(2020, 2021, NA), NA, 31)
  expect_identical(ymd(with_placeholder_year(impute_date_mid(day31))), rbind(c(2020, 7, 31), c(2021, 7, 31), c(0, 7, 31)))
  expect_identical(ymd(with_placeholder_year(impute_date_min(day31))), rbind(c(2020, 1, 31), c(2021, 1, 31), c(0, 1, 31)))
  expect_identical(ymd(with_placeholder_year(impute_date_max(day31))), rbind(c(2020, 12, 31), c(2021, 12, 31), c(9999, 12, 31)))
  # the 30ths of 2020 run from 30 January to 30 December, whose middle is
  # 16 July, nearer 30 July than 30 June
  expect_identical(ymd(impute_date_mid(parttime(2020, NA, 30))), c(2020, 7, 30))
})

test_that("an imputation that cannot hold a recorded day is refused", {
  expect_error(
    impute_date(parttime(NA, 2, 29), "2021-01-01"),
    class = "parttime_impute_day_conflict"
  )
  expect_error(
    impute_time(parttime(2021, NA, 31), month = 2),
    class = "parttime_impute_day_conflict"
  )
  expect_error(
    impute_date(parttime(c(2020, 2020), NA, c(1, 30)), "2019-02-03"),
    "recorded day 30 of element 2.*\\(1 of 2 values\\)",
    class = "parttime_impute_day_conflict"
  )
  # a day imputed, not recorded, still takes the last of its month
  expect_identical(
    unname(vctrs::field(impute_date(parttime(2021, 2), "2000-01-31"), "pttm_mat")[1, "day"]),
    28
  )
  # and a leap year that has the day is kept
  expect_identical(
    unname(vctrs::field(impute_date(parttime(NA, 2, 29), "2024-01-01"), "pttm_mat")[1, 1:3]),
    c(2024, 2, 29)
  )
})

test_that("the way a recorded day is kept cannot be chosen through `...`", {
  leap <- parttime(NA, 2, 29)
  ymd <- function(x) unname(vctrs::field(x, "pttm_mat")[, c("year", "month", "day")])
  # a `.fit_day` given in `...` is not an argument and is refused
  for (value in list("later", "bogus", c("a", "b"))) {
    expect_error(impute_time_max(leap, .fit_day = value), "`.fit_day` is not an argument", fixed = TRUE, class = "parttime_invalid_argument")
  }
  expect_identical(ymd(with_placeholder_year(impute_time_max(leap))), c(9996, 2, 29))
  expect_error(
    impute_time(leap, "2019-01-01", .fit_day = "later"),
    class = "parttime_impute_day_conflict"
  )
  # the matrix method keeps the day as the partial_time method does
  m <- vctrs::field(leap, "pttm_mat")
  expect_identical(unname(with_placeholder_year(impute_time_max(m))[1, c("year", "month", "day")]), c(9996, 2, 29))
  expect_error(impute_time(m, "2019-01-01"), class = "parttime_impute_day_conflict")
})

test_that("a refused imputation names the month it would give", {
  expect_error(
    impute_time(parttime(NA, NA, 31), month = 6),
    "^Imputing month 06 would change the recorded day 31 of element 1,",
    class = "parttime_impute_day_conflict"
  )
  expect_error(
    impute_date(parttime(NA, 2, 29), "-0001-01-01"),
    "^Imputing -0001-02 would change the recorded day 29 of element 1,",
    class = "parttime_impute_day_conflict"
  )
  expect_error(
    impute_date(parttime(NA, 2, 29), "2021-01-01"),
    "^Imputing 2021-02 would change",
    class = "parttime_impute_day_conflict"
  )
})

test_that("the min, max and mid imputations refuse a time or a fit given in `...`", {
  x <- parttime(2019)
  wrappers <- list(
    impute_time_min, impute_time_max, impute_time_mid,
    impute_date_min, impute_date_max, impute_date_mid
  )
  for (f in wrappers) {
    expect_error(f(x, time = "2019-05-05"), "^`time` cannot be given", class = "parttime_invalid_argument")
    expect_error(f(x, fit = "earlier"), "^`fit` cannot be given", class = "parttime_invalid_argument")
    expect_error(f(vctrs::field(x, "pttm_mat"), fit = "later"), class = "parttime_invalid_argument")
  }
  # `tz` and `res` are still their own arguments
  expect_identical(
    unname(vctrs::field(impute_time_min(x, tz = "+0100", res = "month"), "pttm_mat")[1, 1:6]),
    c(2019, 1, NA, NA, NA, NA)
  )
  expect_identical(
    unname(vctrs::field(impute_date_max(x, tz = "Z"), "pttm_mat")[1, 1:3]),
    c(2019, 12, 31)
  )
})

test_that("impute_time() with neither a time nor a field to impute is an error", {
  x <- as.parttime("2019-06")
  needs <- "`impute_time()` needs a `time` to impute from, or fields to impute, such as `month = 1`."
  expect_error(impute_time(x), needs, fixed = TRUE, class = "parttime_invalid_argument")
  # a named argument that is not a field is no field to impute
  expect_error(impute_time(x, tz = 0), needs, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_time(vctrs::field(x, "pttm_mat")), needs, fixed = TRUE, class = "parttime_invalid_argument")
})

test_that("the impute_time_*() and impute_date_*() functions refuse what they do not use", {
  x <- parttime(2001, NA, 31)
  wrappers <- list(
    impute_time_min = impute_time_min, impute_time_max = impute_time_max,
    impute_time_mid = impute_time_mid, impute_date_min = impute_date_min,
    impute_date_max = impute_date_max, impute_date_mid = impute_date_mid
  )
  tail <- paste0(
    " to `impute_time_min()`, `impute_time_max()`, `impute_time_mid()` or the ",
    "`impute_date_*()` functions, which impute from their own time; use ",
    "`impute_time()` to impute given fields, such as `impute_time(x, month = 1)`."
  )
  for (nm in names(wrappers)) {
    f <- wrappers[[nm]]
    for (field in c("year", "month", "day", "hour", "min", "sec", "tzhour")) {
      args <- stats::setNames(list(x, 4), c("x", field))
      expect_error(
        do.call(f, args), paste0("The field `", field, "` cannot be given", tail),
        fixed = TRUE, class = "parttime_invalid_argument", info = paste(nm, field)
      )
    }
    expect_error(
      f(x, bogus = 1), paste0("`bogus` is not an argument of these functions and cannot be given", tail),
      fixed = TRUE, class = "parttime_invalid_argument", info = nm
    )
    # a matrix of fields is refused the same way
    expect_error(f(vctrs::field(x, "pttm_mat"), month = 4), class = "parttime_invalid_argument", info = nm)
  }
  # an unnamed argument past those the function takes
  expect_error(impute_time_min(x, "+0000", "year"), paste0("An argument without a name cannot be given", tail), fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_date_mid(x, "GMT", 4), paste0("An argument without a name cannot be given", tail), fixed = TRUE, class = "parttime_invalid_argument")
  # what they do use still works
  expect_identical(
    unname(vctrs::field(impute_date_min(x, tz = 0, up_to = "year"), "pttm_mat")[, 1:3]),
    c(2001, 1, 31)
  )
})

test_that("the steps of every fit of a recorded day are defined", {
  expect_identical(fit_steps("later"), rep_len(1:12, 24))
  expect_identical(fit_steps("earlier"), rep_len(-(1:12), 24))
  expect_identical(fit_steps("nearest"), as.integer(rbind(1:12, -(1:12))))
})
