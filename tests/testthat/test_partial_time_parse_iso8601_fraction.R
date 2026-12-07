# The seven fields of each value, parsed with no warning of any kind.
silent_fields <- function(x) {
  expect_silent(out <- as.parttime(x))
  unname(as.matrix(out))
}

test_that("a decimal comma is read as a decimal point", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # every place the pattern takes a fraction: of a second and of a minute,
  # with and without separators, alone and before an offset
  cases <- rbind(
    data.frame(text = "2011-06-13T08:35:32,123", min = 35, sec = 32.123, tzhour = 0),
    data.frame(text = "20110613T083532,123", min = 35, sec = 32.123, tzhour = 0),
    data.frame(text = "2011-06-13T08:35:32,5Z", min = 35, sec = 32.5, tzhour = 0),
    data.frame(text = "2011-06-13T08:35:32,25+05:30", min = 35, sec = 32.25, tzhour = 5.5),
    data.frame(text = "20110613T083532,25-0530", min = 35, sec = 32.25, tzhour = -5.5),
    data.frame(text = "2011-06-13T08:35:00,0", min = 35, sec = 0, tzhour = 0),
    data.frame(text = "2011-06-13T08:35,5", min = 35, sec = 30, tzhour = 0),
    data.frame(text = "20110613T0835,5", min = 35, sec = 30, tzhour = 0),
    data.frame(text = "2011-06-13T08:35,25-05:00", min = 35, sec = 15, tzhour = -5),
    data.frame(text = "2011-06-13 08:35,75", min = 35, sec = 45, tzhour = 0)
  )
  expected <- cbind(2011, 6, 13, 8, cases$min, cases$sec, cases$tzhour)
  expect_identical(silent_fields(cases$text), expected)
  # the same values written with a point
  expect_identical(silent_fields(chartr(",", ".", cases$text)), expected)
  # one value, and a comma among values that have none
  expect_identical(silent_fields(cases$text[1]), expected[1, , drop = FALSE])
  expect_identical(
    silent_fields(c("2011-06-13", NA, cases$text[1]))[, 6],
    c(NA, NA, 32.123)
  )
})

test_that("a comma that is not a decimal fraction is not parsed", {
  x <- c(
    "2011-06-13T08:35:32,", "2011-06-13T08:35:32,1,2", "2011-06-13T08:35:32.1,2",
    "2011,06,13", "2011-06-13T08:35:,5"
  )
  expect_identical(
    unname(is.na(suppressWarnings(as.parttime(x)))),
    rep(TRUE, 5)
  )
})

test_that("the CDISC parser still refuses a decimal comma", {
  expect_warning(
    x <- as.parttime("2011-06-13T08:35:32,123", format = parse_cdisc_datetime),
    "could not be parsed"
  )
  expect_true(is.na(x))
})
