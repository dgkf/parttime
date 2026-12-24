test_that("parttime formats to iso8601-style as character", {
  expect_silent(withr::with_options(list(parttime.assume_tz_offset = 0), {
    pttms <- as.parttime(iso8601_dates, warn = FALSE)
  }))

  lapply(pttms, function(pttm) {
    # unquoted, so that a pattern anchored with `$` reaches the offset
    fmt       <- crayon::strip_style(format(pttm, quote = FALSE))
    fmt_tz    <- crayon::strip_style(format(pttm, tz = TRUE, quote = FALSE))
    fmt_no_tz <- crayon::strip_style(format(pttm, tz = FALSE, quote = FALSE))

    if (is.na(pttm))
      expect_equal(fmt, "NA")

    if (!is.na(pttm[, "year"]))
      expect_match(fmt, sprintf("%4.f", pttm[, "year"]))

    if (!is.na(pttm[, "month"]))
      expect_match(fmt, sprintf("%02.f", pttm[, "month"]))

    if (!is.na(pttm[, "day"]))
      expect_match(fmt, sprintf("%02.f", pttm[, "day"]))

    if (!is.na(pttm[, "hour"]))
      expect_match(fmt, sprintf("%02.f", pttm[, "hour"]))

    if (!is.na(pttm[, "min"]))
      expect_match(fmt, sprintf("%02.f", pttm[, "min"]))

    if (!is.na(pttm[, "sec"]))
      expect_match(fmt, sprintf(if (pttm[,"sec"] %% 1 == 0) "%02.f" else "%02.3f", pttm[, "sec"]))

    if (is.na(pttm[, "tzhour"]))
      expect_no_match(fmt, "[+-]\\d{2}:\\d{2}$")

    if (!is.na(pttm[, "tzhour"]))
      expect_match(fmt_tz, sprintf("%02.f:%02.f", pttm[, "tzhour"] %/% 1, pttm[, "tzhour"] %% 1 * 60))

    if (!is.na(pttm[, "tzhour"]))
      expect_no_match(fmt_no_tz, "[+-]\\d{2}:\\d{2}$")
  })
})

plain_format <- function(x, ...) crayon::strip_style(format(x, ..., quote = FALSE))

test_that("format() truncates seconds to the milliseconds it shows", {
  cases <- rbind(
    # rounding these would carry into second 60 or 1, which is not their second
    data.frame(sec = 59.9996, expected = "2019-01-01 00:00:59.999"),
    data.frame(sec = 59.9999999999, expected = "2019-01-01 00:00:59.999"),
    data.frame(sec = 0.9996, expected = "2019-01-01 00:00:00.999"),
    data.frame(sec = 59.9994, expected = "2019-01-01 00:00:59.999"),
    data.frame(sec = 59.999, expected = "2019-01-01 00:00:59.999"),
    # below a millisecond nothing is shown after the second
    data.frame(sec = 12.0004, expected = "2019-01-01 00:00:12"),
    data.frame(sec = 0.0009, expected = "2019-01-01 00:00:00"),
    data.frame(sec = 0.001, expected = "2019-01-01 00:00:00.001"),
    data.frame(sec = 1.5, expected = "2019-01-01 00:00:01.500"),
    # held in binary a little below the millisecond written
    data.frame(sec = 16.017, expected = "2019-01-01 00:00:16.017"),
    data.frame(sec = 0.2169 * 60, expected = "2019-01-01 00:00:13.014"),
    data.frame(sec = 0, expected = "2019-01-01 00:00:00"),
    data.frame(sec = 59, expected = "2019-01-01 00:00:59"),
    data.frame(sec = NA, expected = "2019-01-01 00:00")
  )
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(plain_format(parttime(2019, 1, 1, 0, 0, cases$sec)), cases$expected)
  for (i in seq_len(nrow(cases))) {
    expect_identical(
      plain_format(parttime(2019, 1, 1, 0, 0, cases$sec[i])),
      cases$expected[i]
    )
  }
})

test_that("format() writes every millisecond of a second as it was given", {
  withr::local_options(parttime.assume_tz_offset = 0)
  milli <- 1:999
  for (second in c(0, 7, 59)) {
    expect_identical(
      plain_format(parttime(2019, 1, 1, 0, 0, second + milli / 1000)),
      sprintf("2019-01-01 00:00:%02d.%03d", second, milli)
    )
  }
})

test_that("format() writes a year before 0000 as a sign and four digits", {
  cases <- rbind(
    data.frame(year = -44, expected = "-0044"),
    data.frame(year = -1, expected = "-0001"),
    data.frame(year = -9999, expected = "-9999"),
    data.frame(year = 0, expected = "0000"),
    data.frame(year = 44, expected = "0044"),
    data.frame(year = 2019, expected = "2019"),
    data.frame(year = 9999, expected = "9999")
  )
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(plain_format(parttime(cases$year)), cases$expected)
  expect_identical(
    plain_format(parttime(cases$year, 3, 15)),
    paste0(cases$expected, "-03-15")
  )
  for (i in seq_len(nrow(cases))) {
    expect_identical(plain_format(parttime(cases$year[i])), cases$expected[i])
  }
  # a value with no year keeps its placeholder, with no sign
  expect_identical(plain_format(parttime(NA, 3, 15)), "????-03-15")
  expect_identical(plain_format(parttime(NA)), "NA")
  expect_identical(plain_format(parttime(2019)[0]), character(0))
})

test_that("the text of a year before 0000 reads back as the same value", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- parttime(c(-44, -1, -9999, 0, 44), 3, 15, 10, 30, 15.25)
  expect_identical(
    plain_format(x),
    paste0(c("-0044", "-0001", "-9999", "0000", "0044"), "-03-15 10:30:15.250")
  )
  expect_identical(
    unname(as.matrix(as.parttime(plain_format(x)))),
    unname(as.matrix(x))
  )
})

test_that("format(), print() and as.character() agree on year -44 and on 59.9996 seconds", {
  withr::local_options(parttime.assume_tz_offset = 0)
  cases <- rbind(
    data.frame(
      year = 2019, sec = 59.9996, tzhour = 0,
      shown = "2019-03-15 10:30:59.999", written = "2019-03-15T10:30:59.9996"
    ),
    data.frame(
      year = -44, sec = 15, tzhour = 0,
      shown = "-0044-03-15 10:30:15", written = "-0044-03-15T10:30:15"
    ),
    data.frame(
      year = -44, sec = 59.9996, tzhour = 5.5,
      shown = "-0044-03-15 10:30:59.999+05:30", written = "-0044-03-15T10:30:59.9996+05:30"
    )
  )
  x <- parttime(cases$year, 3, 15, 10, 30, cases$sec, tzhour = cases$tzhour)

  # format() and print() truncate to the millisecond; as.character() keeps the
  # whole fraction, so its text reads back as the value
  expect_identical(plain_format(x), cases$shown)
  printed <- crayon::strip_style(utils::capture.output(print(x)))
  for (i in seq_len(nrow(cases))) {
    expect_identical(plain_format(x[i]), cases$shown[i])
    expect_identical(sum(grepl(paste0("\"", cases$shown[i], "\""), printed, fixed = TRUE)), 1L)
  }
  expect_identical(as.character(x), cases$written)
  expect_identical(
    unname(as.matrix(as.parttime(as.character(x)))),
    unname(as.matrix(x))
  )

  # the date alone, and the timespan of each
  expect_identical(plain_format(parttime(-44, 3, 15)), "-0044-03-15")
  expect_identical(as.character(parttime(-44, 3, 15)), "-0044-03-15")
  expect_identical(
    crayon::strip_style(format(as.timespan(parttime(-44, 3, 15)))),
    "[-0044-03-15 \u2014 -0044-03-16)"
  )
})

test_that("a value with no time of day that format() writes with an offset is not read back", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- parttime(2020, c(NA, 3, 3), c(NA, NA, 4), tzhour = 5.5)
  shown <- plain_format(x)
  expect_identical(shown, c("2020+05:30", "2020-03+05:30", "2020-03-04+05:30"))
  for (text in shown) {
    expect_warning(back <- as.parttime(text), "could not be parsed", info = text)
    expect_identical(is.na(back), TRUE, info = text)
  }
  expect_identical(plain_format(parttime(2020, 3, 4), tz = TRUE), "2020-03-04+00:00")
  expect_warning(back <- as.parttime("2020-03-04+00:00"), "could not be parsed")
  expect_identical(is.na(back), TRUE)

  # with a time of day the text reads back as the value
  timed <- parttime(2020, 3, 4, 10, c(NA, 30, 30), c(NA, NA, 15.25), tzhour = 5.5)
  expect_identical(
    plain_format(timed),
    c("2020-03-04 10+05:30", "2020-03-04 10:30+05:30", "2020-03-04 10:30:15.250+05:30")
  )
  expect_identical(
    unname(as.matrix(as.parttime(plain_format(timed)))),
    unname(as.matrix(timed))
  )
})

test_that("values that are all missing format verbosely, as otherwise", {
  for (verbose in c(TRUE, FALSE)) {
    expect_identical(format(parttime(NA), verbose = verbose), "NA")
    expect_identical(format(parttime(c(NA, NA)), verbose = verbose), c("NA", "NA"))
    expect_identical(format(parttime(NA)[FALSE], verbose = verbose), character(0))
  }
  withr::local_options(parttime.print_verbose = TRUE)
  expect_identical(utils::capture.output(print(as.parttime(NA)))[[2L]], "[1] NA ")
  expect_identical(format(as.timespan(NA)), format(as.timespan(NA), verbose = FALSE))
})
