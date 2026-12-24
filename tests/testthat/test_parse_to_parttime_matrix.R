# A pattern of the user's may name any of the fields; the fields it does not
# name are unknown.  Groups without a name are allowed and are not read.

test_that("a pattern that names some fields reads one-digit months and days", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(
    c("2024-7-3", "2022-5"),
    format = "^(?<year>\\d{4})(-(?<month>\\d{1,2})(-(?<day>\\d{1,2}))?)?$"
  )
  expect_identical(as.character(x), c("2024-07-03", "2022-05"))
  expect_identical(
    unname(as.matrix(x)),
    rbind(c(2024, 7, 3, NA, NA, NA, 0), c(2022, 5, NA, NA, NA, NA, 0))
  )
})

test_that("a pattern may name only the year, or the year and the month", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("y2019", "y0044"), format = "^y(?<year>\\d{4})$")
  expect_identical(
    unname(as.matrix(x)),
    rbind(c(2019, NA, NA, NA, NA, NA, 0), c(44, NA, NA, NA, NA, NA, 0))
  )

  x <- as.parttime(c("3/2019", "12/2020"), format = "^(?<month>\\d{1,2})/(?<year>\\d{4})$")
  expect_identical(
    unname(as.matrix(x)),
    rbind(c(2019, 3, NA, NA, NA, NA, 0), c(2020, 12, NA, NA, NA, NA, 0))
  )
})

test_that("a pattern may name only time fields", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(
    c("10h5", "8h30m15"),
    format = "^(?<hour>\\d{1,2})h(?<min>\\d{1,2})(m(?<sec>\\d{1,2}))?$"
  )
  expect_identical(
    unname(as.matrix(x)),
    rbind(c(NA, NA, NA, 10, 5, NA, 0), c(NA, NA, NA, 8, 30, 15, 0))
  )
})

test_that("text a partial pattern does not match is a parse failure", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_warning(
    x <- as.parttime(c("2024-7-3", "July 2024"), format = "^(?<year>\\d{4})-(?<month>\\d{1,2})-(?<day>\\d{1,2})$"),
    class = "parttime_parse_failure"
  )
  expect_identical(unname(is.na(x)), c(FALSE, TRUE))
})

test_that("a pattern that names no field is an error", {
  for (pattern in c("^(?<yr>\\d{4})$", "^(\\d{4})$", "^\\d{4}$")) {
    expect_error(
      as.parttime("2020", format = pattern),
      "must name at least one capture group for a field",
      class = "parttime_invalid_argument"
    )
    # also when there is no text to read
    expect_error(as.parttime(character(0), format = pattern), class = "parttime_invalid_argument")
    expect_error(parse_to_parttime_matrix("2020", regex = pattern), class = "parttime_invalid_argument")
  }
})

test_that("the pattern the error suggests is anchored, and reads no part of the text", {
  withr::local_options(parttime.assume_tz_offset = 0)
  err <- tryCatch(as.parttime("2020", format = "^(?<yr>\\d{4})$"), error = identity)
  suggested <- sub('.*such as "(.*)"\\.$', "\\1", conditionMessage(err))
  expect_identical(suggested, "^(?<year>\\d{4})$")

  expect_identical(as.character(as.parttime("2020", format = suggested)), "2020")
  # unanchored, the same group would read the year 1234 out of "12345"
  expect_identical(
    as.character(as.parttime("12345", format = "(?<year>\\d{4})")),
    "1234"
  )
  expect_warning(
    x <- as.parttime(c("12345", "x2020", "2020x"), format = suggested),
    class = "parttime_parse_failure"
  )
  expect_identical(unname(is.na(x)), c(TRUE, TRUE, TRUE))
})

test_that("a format function may give a partial_time, which is kept as it is", {
  withr::local_options(parttime.assume_tz_offset = NA)
  given <- parttime(c(2001, 2002), c(6, NA), tzhour = c(-4, NA))
  out <- as.parttime(c("a", "b"), format = function(x) given)
  expect_identical(
    unname(vctrs::field(out, "pttm_mat")),
    unname(vctrs::field(given, "pttm_mat"))
  )
  # the example of `?as.parttime`: text read by a function of the user's
  shifted <- function(x) intToUtf8(utf8ToInt(x) - 16)
  out <- as.parttime("B@BB", format = function(x) as.parttime(shifted(x)))
  expect_identical(unname(vctrs::field(out, "pttm_mat")[, 1:6]), c(2022, NA, NA, NA, NA, NA))
})
