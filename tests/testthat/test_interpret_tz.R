test_that("an offset is read from the '+HHMM' form, in minutes", {
  expect_equal(
    interpret_tz(c("+0530", "-0400", "+0000", "-0545", "0530", "530", "-0000")),
    c(330, -240, 0, -345, 330, 330, 0)
  )
})

test_that("a timezone name is resolved, and may be mixed with offsets", {
  expect_equal(
    interpret_tz(c("UTC", "GMT", "America/New_York", "+0530")),
    c(0, 0, -300, 330)
  )
})

test_that("a numeric offset passes through unchanged", {
  # Numeric input is already minutes, so there is nothing to interpret.
  expect_equal(interpret_tz(c(0, 5.5, -4)), c(0, 5.5, -4))
  expect_equal(interpret_tz(NA), NA)
})

test_that("a missing timezone is a missing offset", {
  # `parttime.assume_tz_offset` is unset far more often than not, and a value
  # whose offset was never recorded has to survive as far as the parttime.
  expect_equal(
    interpret_tz(c("+0530", NA, "UTC", NA_character_)),
    c(330, NA, 0, NA)
  )
})

test_that("an unrecognised timezone is an error, not a missing offset", {
  # A mistyped zone read as an unknown offset would be a silently wrong value.
  # The colon form is not accepted either, and says so the same way.
  expect_error(interpret_tz("bogus"), "Invalid timezone")
  expect_error(interpret_tz(""), "Invalid timezone")
  expect_error(interpret_tz("+05:30"), "Invalid timezone")
  expect_error(interpret_tz(c("+0530", "bogus")), "Invalid timezone")
})

test_that("degenerate input", {
  expect_equal(interpret_tz(character(0)), numeric(0))
  expect_equal(interpret_tz(numeric(0)), numeric(0))
  expect_equal(interpret_tz(NULL), NULL)
})

test_that("a timezone name is resolved at the given instant", {
  at_jan <- as.POSIXct("2001-01-15 12:30:30", tz = "UTC")
  at_jun <- as.POSIXct("2001-06-15 12:30:30", tz = "UTC")
  at_2026 <- as.POSIXct("2026-06-15 12:30:30", tz = "UTC")
  at_1970 <- as.POSIXct("1970-06-15 12:30:30", tz = "UTC")

  expect_equal(interpret_tz("America/New_York", at = c(at_jan, at_jun)), c(-300, -240))
  expect_equal(interpret_tz("Asia/Kathmandu", at = c(at_1970, at_jun, at_2026)), c(330, 345, 345))
  expect_equal(interpret_tz("Europe/Moscow", at = c(at_jan, at_jun, at_2026)), c(180, 240, 180))
  expect_equal(interpret_tz("Pacific/Apia", at = c(at_jun, at_2026)), c(-660, 780))
  expect_equal(interpret_tz(c("UTC", "GMT"), at = at_jun), c(0, 0))
  expect_equal(interpret_tz(c("America/New_York", "+0530"), at = at_jun), c(-240, 330))
})

test_that("missing or empty instants are handled safely", {
  at_na <- as.POSIXct(c("2001-06-15 12:30:30", NA), tz = "UTC")
  expect_equal(interpret_tz("America/New_York", at = at_na), c(-240, NA))

  at_empty <- as.POSIXct(character(0), tz = "UTC")
  expect_equal(interpret_tz("America/New_York", at = at_empty), numeric(0))
  expect_error(interpret_tz("bogus", at = at_empty), "Invalid timezone")
})
