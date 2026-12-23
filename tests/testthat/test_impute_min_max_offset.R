fields_of <- function(x, ...) {
  unname(vctrs::field(x, "pttm_mat")[, c(...), drop = TRUE])
}

# The instant a complete value names, read from its fields so that the answer
# does not rest on the package's own conversion to a date-time.
instant_utc <- function(x) {
  mat <- vctrs::field(x, "pttm_mat")
  local <- ISOdatetime(
    mat[, "year"], mat[, "month"], mat[, "day"],
    mat[, "hour"], mat[, "min"], mat[, "sec"],
    tz = "UTC"
  )
  unname(format(local - mat[, "tzhour"] * 3600, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
}

# The earliest and the latest instant, in UTC, of values read with no offset
# assumed.  A clock time comes first at +14:00 and last at -12:00.
bounds_offset_unknown <- rbind(
  data.frame(value = "2019", min = "2018-12-31 10:00:00", max = "2020-01-01 11:59:59"),
  data.frame(value = "2019-06", min = "2019-05-31 10:00:00", max = "2019-07-01 11:59:59"),
  data.frame(value = "2020-02", min = "2020-01-31 10:00:00", max = "2020-03-01 11:59:59"),
  data.frame(value = "2019-06-15", min = "2019-06-14 10:00:00", max = "2019-06-16 11:59:59"),
  data.frame(value = "2019-06-15T10", min = "2019-06-14 20:00:00", max = "2019-06-15 22:59:59"),
  data.frame(value = "2019-06-15T10:30", min = "2019-06-14 20:30:00", max = "2019-06-15 22:30:59"),
  data.frame(value = "2019-06-15T10:30:15", min = "2019-06-14 20:30:15", max = "2019-06-15 22:30:15"),
  # a recorded offset is kept
  data.frame(value = "2019-06-15T10:30+02:00", min = "2019-06-15 08:30:00", max = "2019-06-15 08:30:59"),
  data.frame(value = "2019-06-15T10:30:15+02:00", min = "2019-06-15 08:30:15", max = "2019-06-15 08:30:15"),
  data.frame(value = "2019-06-15T10:30:15-05:30", min = "2019-06-15 16:00:15", max = "2019-06-15 16:00:15")
)

# The same values read with UTC assumed.
bounds_offset_utc <- rbind(
  data.frame(value = "2019", min = "2019-01-01 00:00:00", max = "2019-12-31 23:59:59"),
  data.frame(value = "2019-06", min = "2019-06-01 00:00:00", max = "2019-06-30 23:59:59"),
  data.frame(value = "2020-02", min = "2020-02-01 00:00:00", max = "2020-02-29 23:59:59"),
  data.frame(value = "2019-06-15", min = "2019-06-15 00:00:00", max = "2019-06-15 23:59:59"),
  data.frame(value = "2019-06-15T10", min = "2019-06-15 10:00:00", max = "2019-06-15 10:59:59"),
  data.frame(value = "2019-06-15T10:30", min = "2019-06-15 10:30:00", max = "2019-06-15 10:30:59"),
  data.frame(value = "2019-06-15T10:30:15", min = "2019-06-15 10:30:15", max = "2019-06-15 10:30:15"),
  data.frame(value = "2019-06-15T10:30+02:00", min = "2019-06-15 08:30:00", max = "2019-06-15 08:30:59"),
  data.frame(value = "2019-06-15T10:30:15+02:00", min = "2019-06-15 08:30:15", max = "2019-06-15 08:30:15"),
  data.frame(value = "2019-06-15T10:30:15-05:30", min = "2019-06-15 16:00:15", max = "2019-06-15 16:00:15")
)

test_that("the minimum is the earliest instant and the maximum the latest when the offset is unknown", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(bounds_offset_unknown$value)

  expect_identical(instant_utc(impute_time_min(x)), bounds_offset_unknown$min)
  expect_identical(instant_utc(impute_time_max(x)), bounds_offset_unknown$max)
  expect_identical(
    instant_utc(impute_time_min(x)) <= instant_utc(impute_time_max(x)),
    rep(TRUE, length(x))
  )

  recorded <- c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)
  expect_identical(
    fields_of(impute_time_min(x), "tzhour"),
    ifelse(recorded, c(rep(NA, 7), 2, 2, -5.5), 14)
  )
  expect_identical(
    fields_of(impute_time_max(x), "tzhour"),
    ifelse(recorded, c(rep(NA, 7), 2, 2, -5.5), -12)
  )
  expect_identical(
    fields_of(impute_time_mid(x), "tzhour"),
    ifelse(recorded, c(rep(NA, 7), 2, 2, -5.5), 0)
  )
})

test_that("the minimum and the maximum are unchanged when UTC is assumed", {
  for (opt in list(NULL, 0, "UTC")) {
    withr::local_options(parttime.assume_tz_offset = opt)
    x <- as.parttime(bounds_offset_utc$value)

    expect_identical(instant_utc(impute_time_min(x)), bounds_offset_utc$min)
    expect_identical(instant_utc(impute_time_max(x)), bounds_offset_utc$max)
    expect_identical(fields_of(impute_time_min(x), "tzhour"), c(rep(0, 7), 2, 2, -5.5))
    expect_identical(fields_of(impute_time_max(x), "tzhour"), c(rep(0, 7), 2, 2, -5.5))
    expect_identical(fields_of(impute_time_mid(x), "tzhour"), c(rep(0, 7), 2, 2, -5.5))
    expect_identical(
      fields_of(impute_time_mid(x[1]), "year", "month", "day", "hour", "min", "sec"),
      c(2019, 6, 15, 12, 30, 30)
    )
  }
})

test_that("an unknown offset is imputed from `tz` whatever offset is assumed", {
  for (opt in list(NULL, 0, "+0200", NA)) {
    withr::local_options(parttime.assume_tz_offset = opt)
    x <- parttime(2019, 6, 15, tzhour = NA)

    expect_identical(instant_utc(impute_time_min(x)), "2019-06-14 10:00:00")
    expect_identical(instant_utc(impute_time_max(x)), "2019-06-16 11:59:59")
    expect_identical(instant_utc(impute_time_mid(x)), "2019-06-15 12:30:30")
    expect_identical(fields_of(impute_time_min(x), "tzhour"), 14)
    expect_identical(fields_of(impute_time_max(x), "tzhour"), -12)
    expect_identical(fields_of(impute_time_mid(x), "tzhour"), 0)

    expect_identical(fields_of(impute_time_min(x, tz = "-0530"), "tzhour"), -5.5)
    expect_identical(fields_of(impute_time_max(x, tz = "+05:45"), "tzhour"), 5.75)
    expect_identical(fields_of(impute_time_mid(x, tz = 60), "tzhour"), 1)
  }
})

test_that("the minimum and the maximum handle missing, single and empty input", {
  for (opt in list(NULL, NA)) {
    withr::local_options(parttime.assume_tz_offset = opt)

    expect_identical(is.na(impute_time_min(as.parttime(NA))), TRUE)
    expect_identical(is.na(impute_time_max(as.parttime(NA))), TRUE)
    expect_identical(fields_of(impute_time_min(as.parttime(NA)), "tzhour"), NA_real_)
    expect_identical(fields_of(impute_time_max(as.parttime(NA)), "tzhour"), NA_real_)

    expect_identical(length(impute_time_min(as.parttime(character(0)))), 0L)
    expect_identical(length(impute_time_max(as.parttime(character(0)))), 0L)

    mixed <- impute_time_max(as.parttime(c(NA, "2019-06-15T10:30:15+02:00")))
    expect_identical(is.na(mixed), c(TRUE, FALSE))
    expect_identical(fields_of(mixed, "tzhour"), c(NA, 2))
  }
})
