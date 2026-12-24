# The option `parttime.assume_tz_offset` and the `tz` argument of the
# imputation functions take the same forms, so each table is run against both.

offset_text_accepted <- rbind(
  data.frame(form = "UTC", minutes = 0),
  data.frame(form = "GMT", minutes = 0),
  data.frame(form = "Z", minutes = 0),
  # "+HHMM"; the sign and a leading zero may be left out
  data.frame(form = "+0000", minutes = 0),
  data.frame(form = "-0000", minutes = 0),
  data.frame(form = "-000", minutes = 0),
  data.frame(form = "+0530", minutes = 330),
  data.frame(form = "-0530", minutes = -330),
  data.frame(form = "0530", minutes = 330),
  data.frame(form = "530", minutes = 330),
  data.frame(form = "+530", minutes = 330),
  data.frame(form = "-530", minutes = -330),
  data.frame(form = "+0059", minutes = 59),
  data.frame(form = "-0001", minutes = -1),
  data.frame(form = "+0545", minutes = 345),
  data.frame(form = "+1400", minutes = 840),
  data.frame(form = "-1200", minutes = -720),
  data.frame(form = "+2500", minutes = 1500),
  # "+HH:MM"
  data.frame(form = "+00:00", minutes = 0),
  data.frame(form = "-00:00", minutes = 0),
  data.frame(form = "+05:30", minutes = 330),
  data.frame(form = "-05:30", minutes = -330),
  data.frame(form = "-03:30", minutes = -210),
  data.frame(form = "+00:59", minutes = 59),
  data.frame(form = "+14:00", minutes = 840),
  # "+HH"
  data.frame(form = "+00", minutes = 0),
  data.frame(form = "-00", minutes = 0),
  data.frame(form = "+05", minutes = 300),
  data.frame(form = "-05", minutes = -300),
  data.frame(form = "+14", minutes = 840),
  data.frame(form = "-12", minutes = -720)
)

# a number is a count of minutes, whatever its size
offset_numbers_accepted <- list(0, 0L, -240, 330L, 90.5, 900, -0.5)

# zone names: refused by the option, read by the `tz` of the imputations
offset_zone_names <- c("America/New_York", "Europe/London", "Etc/GMT+5", "Asia/Kathmandu")

offset_text_refused <- c(
  offset_zone_names,
  # neither an offset nor a zone name
  "local", "bogus", "America/New_Yrok",
  # not the spelling of UTC that is accepted
  "utc", "gmt", "z", "UTC ", " Z",
  # a bare number does not say whether it counts hours or minutes
  "", "0", "-0", "5", "14", "+5", "-5", "5.5", "+5.5",
  # the forms with a colon or with hours alone need the sign and two digits
  "05:30", "5:30", "+5:30", "+05:3", "+05:300", "+005:30", "+05:", "05",
  # minutes are below 60
  "+0560", "+0199", "+05:60", "-05:99",
  # neither more nor less than an offset
  " +0530", "+0530 ", "+05300", "+0530Z", "+-0530", "++0530", "+05-30", "+",
  "NA"
)

not_one_offset <- list(
  c(0, 60), numeric(0), character(0), c("UTC", "GMT"), c("+0530", NA), TRUE,
  list(0), factor("UTC"), as.Date("2019-07-01"), 1i
)

refusal <- function(what, txt) {
  paste0(
    what, " is \"", txt, "\", which is not \"UTC\", \"GMT\", \"Z\" or a ",
    "\"+HHMM\", \"+HH:MM\" or \"+HH\" offset. A time zone name is supported ",
    "only by the `tz` of the imputation functions. See `?parttime_options`."
  )
}

# the refusal of text in the `tz` of an imputation
tz_refusal <- function(txt) {
  paste0(
    "`tz` is \"", txt, "\", which is neither an offset (\"UTC\", \"GMT\", \"Z\", ",
    "\"+HHMM\", \"+HH:MM\" or \"+HH\") nor a time zone name in `OlsonNames()`. ",
    "See `?impute_time`."
  )
}

option_offset <- function(opt) {
  withr::with_options(list(parttime.assume_tz_offset = opt), assumed_tz_offset())
}

tzhour_of <- function(x) {
  unname(vctrs::field(x, "pttm_mat")[, "tzhour"])
}

# The offset, in hours, that `tz` gives a value which has none, imputed from a
# time which has none either.
imputed_tzhour <- function(tz) {
  x <- parttime(2019, 6, 15, tzhour = NA)
  time <- parttime(2000, 1, 1, 0, 0, 0, tzhour = NA)
  tzhour_of(impute_time(x, time, tz = tz))
}

test_that("every accepted text form gives its minutes", {
  for (i in seq_len(nrow(offset_text_accepted))) {
    form <- offset_text_accepted$form[i]
    minutes <- offset_text_accepted$minutes[i]
    expect_identical(option_offset(form), minutes, info = form)
    expect_identical(imputed_tzhour(form), minutes / 60, info = form)
    expect_identical(as_offset_minutes(form, "`tz`"), minutes, info = form)
  }
  # no offset is a negative zero, which would print with a minus sign
  zero <- offset_text_accepted$form[offset_text_accepted$minutes == 0]
  expect_identical(
    sprintf("%+.0f", vapply(zero, option_offset, numeric(1), USE.NAMES = FALSE)),
    rep("+0", length(zero))
  )
})

test_that("a number is a count of minutes", {
  for (number in offset_numbers_accepted) {
    expect_identical(option_offset(number), as.numeric(number), info = number)
    expect_identical(imputed_tzhour(number), as.numeric(number) / 60, info = number)
  }
})

test_that("imputation keeps the minutes of an offset on either side of UTC", {
  expect_identical(imputed_tzhour("+0530"), 5.5)
  expect_identical(imputed_tzhour("-0530"), -5.5)
  expect_identical(imputed_tzhour("+05:45"), 5.75)
  expect_identical(imputed_tzhour(-210), -3.5)
  expect_identical(imputed_tzhour(45), 0.75)
  expect_identical(imputed_tzhour(-45), -0.75)
})

test_that("every refused text form is an error that names what was given", {
  for (txt in offset_text_refused) {
    expect_error(
      option_offset(txt),
      refusal("The option `parttime.assume_tz_offset`", txt),
      fixed = TRUE, info = txt, class = "parttime_invalid_argument"
    )
    if (!txt %in% offset_zone_names) {
      expect_error(imputed_tzhour(txt), tz_refusal(txt), fixed = TRUE, info = txt, class = "parttime_invalid_argument")
    }
  }
  # the zone names give the offset the zone has at the value imputed
  expect_identical(vapply(offset_zone_names, imputed_tzhour, numeric(1), USE.NAMES = FALSE), c(-4, 1, -5, 5.75))
})

test_that("a value that is not one offset is refused", {
  for (value in not_one_offset) {
    expect_error(
      option_offset(value),
      "The option `parttime.assume_tz_offset` must be one number of minutes, one offset as text",
      fixed = TRUE, info = deparse(value)
    )
    expect_error(
      imputed_tzhour(value),
      "`tz` must be one offset or time zone name, or one for each of the 1 values",
      fixed = TRUE, info = deparse(value), class = "parttime_invalid_argument"
    )
  }
  expect_error(imputed_tzhour(NULL), "`tz` must be one offset or time zone name", fixed = TRUE, class = "parttime_invalid_argument")
  for (value in c(Inf, -Inf)) {
    expect_error(
      option_offset(value),
      "The option `parttime.assume_tz_offset` must be a finite number of minutes.",
      fixed = TRUE
    )
    expect_error(imputed_tzhour(value), "`tz` must be a finite number of minutes.", fixed = TRUE, class = "parttime_invalid_argument")
  }
})

test_that("NA asks that no offset be assumed", {
  for (value in list(NA, NA_real_, NA_integer_, NA_character_, NaN)) {
    expect_identical(option_offset(value), NA_real_)
    expect_identical(imputed_tzhour(value), NA_real_)
  }
})

test_that("every function that takes `tz` reads it the same way", {
  # no offset is assumed, so that a value read from text has none to keep
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime("2019-06-15")

  expect_identical(tzhour_of(impute_time(x, "2000-01-01T00:00:00", tz = "-0530")), -5.5)
  expect_identical(tzhour_of(impute_time("2019-06-15", "2000-01-01T00:00:00", tz = "-0530")), -5.5)
  expect_identical(tzhour_of(impute_time(x, hour = 1, min = 2, sec = 3, tz = "-0530")), -5.5)
  expect_identical(tzhour_of(impute_time_min(x, tz = "-0530")), -5.5)
  expect_identical(tzhour_of(impute_time_mid(x, tz = "-05:30")), -5.5)
  expect_identical(tzhour_of(impute_time_max(x, tz = -330)), -5.5)
  expect_identical(tzhour_of(impute_time_min(x, tz = "-0530", res = "sec")), -5.5)

  # the bounds of a comparison are imputed as matrices
  mat <- vctrs::field(x, "pttm_mat")
  time <- vctrs::field(as.parttime("2000-01-01T00:00:00"), "pttm_mat")
  expect_identical(unname(impute_time(mat, time, tz = "-0530")[, "tzhour"]), -5.5)

  # a zone name: British Summer Time in June, where the value is complete
  london <- "Europe/London"
  expect_identical(tzhour_of(impute_time(x, "2000-01-01T00:00:00", tz = london)), 1)
  expect_identical(tzhour_of(impute_time("2019-06-15", "2000-01-01T00:00:00", tz = london)), 1)
  expect_identical(tzhour_of(impute_time(x, hour = 1, min = 2, sec = 3, tz = london)), 1)
  expect_identical(tzhour_of(impute_time_min(x, tz = london)), 1)
  expect_identical(tzhour_of(impute_time_mid(x, tz = london)), 1)
  expect_identical(tzhour_of(impute_time_max(x, tz = london)), 1)
  expect_identical(unname(impute_time(mat, time, tz = london)[, "tzhour"]), 1)
  # a value left incomplete takes no offset
  expect_identical(tzhour_of(impute_time(x, hour = 1, tz = london)), NA_real_)
  expect_identical(tzhour_of(impute_date_min(x, tz = london)), NA_real_)

  refused <- tz_refusal("Europe/Londn")
  expect_error(impute_time(x, "2000-01-01T00:00:00", tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_time("2019-06-15", "2000-01-01", tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_time(x, hour = 1, tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_time_min(x, tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_time_mid(x, tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_time_max(x, tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_date(x, "2000-01-01", tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_date_min(x, tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_date_mid(x, tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_date_max(x, tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  expect_error(impute_time(mat, time, tz = "Europe/Londn"), refused, fixed = TRUE, class = "parttime_invalid_argument")
  # a date-time has its own offset, and a `tz` it has no use for is still read
  expect_error(
    impute_time(as.POSIXct("2019-06-15 10:00:00", tz = "UTC"), "2000-01-01", tz = "Europe/Londn"),
    refused, fixed = TRUE, class = "parttime_invalid_argument"
  )
})

test_that("a vector of offsets as text is read element by element", {
  expect_identical(
    offset_text_minutes(c("+0530", NA, "Z", "-05:45", "+14"), "`x`"),
    c(330, NA, 0, -345, 840)
  )
  expect_identical(offset_text_minutes(character(0), "`x`"), numeric(0))
  expect_identical(offset_text_minutes(NA_character_, "`x`"), NA_real_)
  expect_identical(offset_text_minutes("+0100", "`x`"), 60)
  expect_error(
    offset_text_minutes(c("+0530", "bogus", "local"), "`x`"),
    refusal("`x`", "bogus"),
    fixed = TRUE
  )
})

test_that("the offset of a date-time is read from the value", {
  withr::local_options(parttime.assume_tz_offset = 0)
  times <- as.POSIXct(c("2019-01-15 10:00:00", "2019-07-15 10:00:00", NA), tz = "America/New_York")
  expect_identical(tzhour_of(as.parttime(times)), c(-5, -4, NA))
  kolkata <- as.POSIXct("2019-01-15 10:00:00", tz = "Asia/Kolkata")
  expect_identical(tzhour_of(as.parttime(kolkata)), 5.5)
})
