pttm_fields <- function(x, ...) {
  unname(vctrs::field(x, "pttm_mat")[, c(...), drop = TRUE])
}

test_that("imputing the date keeps the offset a value recorded", {
  for (opt in list(0, NA)) {
    withr::local_options(parttime.assume_tz_offset = opt)

    # April 2015 at +02:00, day and time unknown.  The date is imputed, the time
    # stays unknown, and +02:00 is still how the value's clock reads.
    x <- parttime(year = 2015, month = 4, day = NA, hour = NA, min = NA, sec = NA, tzhour = 2)
    expect_equal(tz(impute_date_min(x)), 120)
    expect_equal(
      pttm_fields(impute_date_min(x), "year", "month", "day", "hour", "tzhour"),
      c(2015, 4, 1, NA, 2)
    )
    expect_equal(pttm_fields(impute_date_mid(x), "day", "hour", "tzhour"), c(15, NA, 2))
    expect_equal(pttm_fields(impute_date_max(x), "day", "hour", "tzhour"), c(30, NA, 2))
    expect_equal(pttm_fields(impute_date(x, "2000-06-20"), "day", "hour", "tzhour"), c(20, NA, 2))
    expect_equal(pttm_fields(impute_time(x, day = 7), "day", "hour", "tzhour"), c(7, NA, 2))

    # the 13th of an unknown month
    y <- parttime(year = 2015, month = NA, day = 13, tzhour = 2)
    expect_equal(pttm_fields(impute_date_min(y), "month", "day", "tzhour"), c(1, 13, 2))
    expect_equal(pttm_fields(impute_date_max(y), "month", "day", "tzhour"), c(12, 13, 2))
  }
})

test_that("imputing to a resolution keeps the offset a value recorded", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- parttime(year = 2015, month = 4, tzhour = 2)

  expect_equal(pttm_fields(impute_time_min(x, res = "hour"), "day", "hour", "min", "tzhour"), c(1, 0, NA, 2))
  expect_equal(pttm_fields(impute_time_max(x, res = "min"), "day", "hour", "min", "tzhour"), c(30, 23, 59, 2))
  expect_equal(pttm_fields(impute_time_mid(x, res = "month"), "month", "day", "tzhour"), c(4, NA, 2))
})

test_that("every recorded offset is kept, whatever its sign or fraction", {
  withr::local_options(parttime.assume_tz_offset = 0)

  # +00:00, +02:00, -05:00, +05:30, -05:30, +05:45, -03:30 and none recorded
  offsets <- c(0, 2, -5, 5.5, -5.5, 5.75, -3.5, NA)
  x <- parttime(year = 2015, month = 4, tzhour = offsets)

  expect_equal(pttm_fields(impute_date_min(x), "tzhour"), offsets)
  expect_equal(pttm_fields(impute_date_max(x), "tzhour"), offsets)
  expect_equal(pttm_fields(impute_date_min(x), "day"), rep(1, 8))
  expect_equal(pttm_fields(impute_date_max(x), "day"), rep(30, 8))
})

test_that("a value with no offset is not given one while its time is unknown", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime("2015-04")

  expect_equal(pttm_fields(impute_date_min(x), "day", "tzhour"), c(1, NA))
  expect_equal(pttm_fields(impute_date_max(x), "day", "tzhour"), c(30, NA))
})

test_that("keeping the offset does not change what else imputation returns", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- parttime(year = 2015, month = 4, tzhour = 2)

  # a value imputed to completion had its offset before and has it now
  expect_equal(
    pttm_fields(impute_time_min(x), "year", "month", "day", "hour", "min", "sec", "tzhour"),
    c(2015, 4, 1, 0, 0, 0, 2)
  )
  # an imputed day is still withdrawn when the month before it stays unknown
  expect_equal(
    pttm_fields(impute_time(parttime(year = 2015, tzhour = 2), day = 7), "month", "day", "tzhour"),
    c(NA, NA, 2)
  )
})

test_that("imputing the date handles missing, mixed and empty input", {
  withr::local_options(parttime.assume_tz_offset = NA)

  expect_equal(impute_date_min(as.parttime(NA)), as.parttime(NA))

  x <- vctrs::vec_c(
    as.parttime(NA),
    parttime(year = 2015, month = 4, tzhour = 2),
    as.parttime("2015-04-13T10:30:15-05:30"),
    as.parttime("2015")
  )
  out <- impute_date_max(x)
  expect_equal(is.na(out), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(pttm_fields(out, "month"), c(NA, 4, 4, 12))
  expect_equal(pttm_fields(out, "day"), c(NA, 30, 13, 31))
  expect_equal(pttm_fields(out, "hour"), c(NA, NA, 10, NA))
  expect_equal(pttm_fields(out, "tzhour"), c(NA, 2, -5.5, NA))

  expect_equal(length(impute_date_min(as.parttime(character(0)))), 0L)
})

test_that("a value left with no date and no time carries no offset", {
  for (opt in list(0, NA)) {
    withr::local_options(parttime.assume_tz_offset = opt)

    # Only an offset is recorded, beside April 2015 at the same offset.  The
    # offset stands on a result exactly when a date or time component does.
    out <- impute_date_min(parttime(year = c(NA, 2015), month = c(NA, 4), tzhour = 2))
    empty <- is.na(pttm_fields(out, "year")) & is.na(pttm_fields(out, "month")) &
      is.na(pttm_fields(out, "day")) & is.na(pttm_fields(out, "hour")) &
      is.na(pttm_fields(out, "min")) & is.na(pttm_fields(out, "sec"))

    expect_equal(is.na(pttm_fields(out, "tzhour")), empty)
    expect_equal(is.na(out), empty)
    expect_equal(empty[2], FALSE)
    expect_equal(pttm_fields(out, "tzhour")[2], 2)
  }
})

test_that("imputing with a timezone name resolves offsets at each value's instant", {
  withr::local_options(parttime.assume_tz_offset = NA)

  # DST and historical offset changes across a mixed vector
  x <- as.parttime(c("2001-01-15", "2001-06-15", NA, "2001-06-15T10:00:00+02:00"))
  expect_equal(
    pttm_fields(impute_time_mid(x, tz = "America/New_York"), "tzhour"),
    c(-5, -4, NA, 2)
  )

  # Zones whose standard offset or date line placement changed since 1970
  expect_equal(
    pttm_fields(impute_time_mid(as.parttime(c("1970-06-15", "2001-06-15")), tz = "Asia/Kathmandu"), "tzhour"),
    c(5.5, 5.75)
  )
  expect_equal(
    pttm_fields(impute_time_mid(as.parttime(c("2001-01-15", "2001-06-15", "2026-06-15")), tz = "Europe/Moscow"), "tzhour"),
    c(3, 4, 3)
  )
  expect_equal(
    pttm_fields(impute_time_mid(as.parttime(c("2001-06-15", "2026-06-15")), tz = "Pacific/Apia"), "tzhour"),
    c(-11, 13)
  )

  # Min and max on a DST transition day see standard and daylight time
  expect_equal(pttm_fields(impute_time_min(as.parttime("2020-03-08"), tz = "America/New_York"), "tzhour"), -5)
  expect_equal(pttm_fields(impute_time_max(as.parttime("2020-03-08"), tz = "America/New_York"), "tzhour"), -4)

  # Month-end normalization runs before resolving the zone offset
  expect_equal(pttm_fields(impute_time_max(as.parttime("2020-02"), tz = "America/New_York"), "tzhour"), -5)

  # Empty input still validates the timezone name
  expect_equal(length(impute_time_mid(as.parttime(character(0)), tz = "America/New_York")), 0L)
  expect_error(impute_time_mid(as.parttime(character(0)), tz = "bogus"), "Invalid timezone")
})

test_that("imputing preserves fractional minutes for explicit offsets", {
  withr::local_options(parttime.assume_tz_offset = NA)

  x <- as.parttime("2001-06-15")
  expect_equal(pttm_fields(impute_time_mid(x, tz = "+0530"), "tzhour"), 5.5)
  expect_equal(pttm_fields(impute_time_mid(x, tz = "-0430"), "tzhour"), -4.5)
  expect_equal(pttm_fields(impute_time_mid(x, tz = "+0545"), "tzhour"), 5.75)
})

test_that("impute_time.matrix resolves timezone names per row", {
  withr::local_options(parttime.assume_tz_offset = NA)

  mat <- vctrs::field(as.parttime(c("2001-01-15", "2001-06-15")), "pttm_mat")
  out <- impute_time(mat, time = time_mid(), tz = "America/New_York")
  expect_equal(unname(out[, "tzhour"]), c(-5, -4))
})
