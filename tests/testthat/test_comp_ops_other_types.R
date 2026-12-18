# A year, a day, one time on that day, a later month and a missing value.
other_type_values <- function() {
  as.parttime(c("2019", "2020-06-01", "2020-06-01T12:00:00", "2021-02", NA))
}

# `value op other` for each element of `other_type_values()`, where `other` is
# the day 2020-06-01 (`date`) or noon UTC on that day (`time`).
other_type_cases <- function() {
  rbind(
    data.frame(
      op = "<", swapped = ">",
      date = I(list(c(TRUE, NA, NA, FALSE, NA))),
      time = I(list(c(TRUE, NA, FALSE, FALSE, NA)))
    ),
    data.frame(
      op = "<=", swapped = ">=",
      date = I(list(c(TRUE, NA, NA, FALSE, NA))),
      time = I(list(c(TRUE, NA, TRUE, FALSE, NA)))
    ),
    data.frame(
      op = ">", swapped = "<",
      date = I(list(c(FALSE, NA, NA, TRUE, NA))),
      time = I(list(c(FALSE, NA, FALSE, TRUE, NA)))
    ),
    data.frame(
      op = ">=", swapped = "<=",
      date = I(list(c(FALSE, NA, NA, TRUE, NA))),
      time = I(list(c(FALSE, NA, TRUE, TRUE, NA)))
    ),
    data.frame(
      op = "==", swapped = "==",
      date = I(list(c(FALSE, NA, NA, FALSE, NA))),
      time = I(list(c(FALSE, NA, TRUE, FALSE, NA)))
    ),
    data.frame(
      op = "!=", swapped = "!=",
      date = I(list(c(TRUE, NA, NA, TRUE, NA))),
      time = I(list(c(TRUE, NA, FALSE, TRUE, NA)))
    )
  )
}

test_that("a Date on either side compares as a day with no time of day", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  x <- other_type_values()
  date <- as.Date("2020-06-01")
  cases <- other_type_cases()

  for (i in seq_len(nrow(cases))) {
    op <- cases$op[i]
    swapped <- cases$swapped[i]

    cmp <- do.call(op, list(x, date))
    expect_s3_class(cmp, "partial_time_logical")
    expect_identical(as.logical(cmp), cases$date[[i]], info = paste("x", op, "Date"))

    cmp <- do.call(swapped, list(date, x))
    expect_s3_class(cmp, "partial_time_logical")
    expect_identical(as.logical(cmp), cases$date[[i]], info = paste("Date", swapped, "x"))
  }
})

test_that("a POSIXct or POSIXlt on either side compares as the time it is", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  x <- other_type_values()
  times <- list(
    POSIXct = as.POSIXct("2020-06-01 12:00:00", tz = "UTC"),
    POSIXlt = as.POSIXlt("2020-06-01 12:00:00", tz = "UTC")
  )
  cases <- other_type_cases()

  for (type in names(times)) {
    for (i in seq_len(nrow(cases))) {
      op <- cases$op[i]
      swapped <- cases$swapped[i]

      cmp <- do.call(op, list(x, times[[type]]))
      expect_s3_class(cmp, "partial_time_logical")
      expect_identical(as.logical(cmp), cases$time[[i]], info = paste("x", op, type))

      cmp <- do.call(swapped, list(times[[type]], x))
      expect_s3_class(cmp, "partial_time_logical")
      expect_identical(as.logical(cmp), cases$time[[i]], info = paste(type, swapped, "x"))
    }
  }
})

test_that("a comparison with a Date or POSIXct gives no warning", {
  x <- as.parttime("2019")
  expect_no_warning(x < as.Date("2020-06-01"))
  expect_no_warning(as.Date("2020-06-01") > x)
  expect_no_warning(x == as.POSIXct("2020-06-01 12:00:00", tz = "UTC"))
  expect_no_warning(as.POSIXct("2020-06-01 12:00:00", tz = "UTC") != x)
})

test_that("a date-time is compared at its own UTC offset", {
  noon_utc <- as.parttime("2020-06-01T12:00:00+00:00")
  # "Etc/GMT+5" is five hours behind UTC all year
  behind <- as.POSIXct("2020-06-01 07:00:00", tz = "Etc/GMT+5")

  expect_identical(as.logical(noon_utc == behind), TRUE)
  expect_identical(as.logical(behind == noon_utc), TRUE)
  expect_identical(as.logical(noon_utc < behind + 1), TRUE)
  expect_identical(as.logical(behind + 1 > noon_utc), TRUE)
  expect_identical(
    as.logical(as.parttime("2020-06-01T14:00:00+02:00") == as.POSIXct("2020-06-01 12:00:00", tz = "UTC")),
    TRUE
  )
})

test_that("a Date keeps its per-field answers for possibly() and definitely()", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  cmp <- as.parttime("2020-06-01") == as.Date("2020-06-01")
  expect_identical(as.logical(cmp), NA)
  expect_identical(possibly(cmp), TRUE)
  expect_identical(definitely(cmp), FALSE)
  expect_identical(definitely(cmp, by = "day"), TRUE)
})

test_that("a Date or POSIXct side is recycled, and its degenerate values answer", {
  x <- as.parttime("2020")

  expect_identical(as.logical(x < as.Date(c("2019-01-01", "2021-01-01"))), c(FALSE, TRUE))
  expect_identical(as.logical(as.Date(c("2019-01-01", "2021-01-01")) < x), c(TRUE, FALSE))

  expect_identical(as.logical(x < as.Date(NA)), NA)
  expect_identical(as.logical(as.Date(NA) == x), NA)
  expect_identical(as.logical(x < as.POSIXct(NA)), NA)
  expect_identical(as.logical(as.POSIXct(NA) == x), NA)

  expect_identical(as.logical(x < as.Date(character(0))), logical(0))
  expect_identical(as.logical(as.POSIXct(character(0), tz = "UTC") == x), logical(0))

  expect_error(
    as.parttime(c("2019", "2020")) < as.Date(c("2019-01-01", "2020-01-01", "2021-01-01")),
    class = "vctrs_error_incompatible_size"
  )
})

test_that("a character on either side is read as a partial time", {
  withr::local_options(parttime.assume_tz_offset = NULL)
  x <- as.parttime(c("2019", "2020-06-01", "2021-02", NA))

  expect_identical(as.logical(x < "2020"), c(TRUE, NA, FALSE, NA))
  expect_identical(as.logical("2020" > x), c(TRUE, NA, FALSE, NA))
  expect_identical(as.logical(x == "2019"), c(NA, FALSE, FALSE, NA))
  expect_identical(as.logical("2019" != x), c(NA, TRUE, TRUE, NA))
  expect_identical(as.logical(x >= c("2019-06", "2019-06", "2021-02-03", "2020")), c(NA, TRUE, NA, NA))
  expect_identical(as.logical(x <= NA_character_), c(NA, NA, NA, NA))
})

test_that("a character that is not a partial time warns and compares as missing", {
  x <- as.parttime(c("2019", "2021"))

  expect_warning(cmp <- x < "not a date", "could not be parsed")
  expect_identical(as.logical(cmp), c(NA, NA))
  expect_warning(cmp <- "not a date" == x, "could not be parsed")
  expect_identical(as.logical(cmp), c(NA, NA))
})

test_that("a bare NA on either side compares as a missing value", {
  x <- as.parttime(c("2019", "2021"))

  for (op in other_type_cases()$op) {
    expect_identical(as.logical(do.call(op, list(x, NA))), c(NA, NA), info = op)
    expect_identical(as.logical(do.call(op, list(NA, x))), c(NA, NA), info = op)
  }
})

test_that("a missing number on either side is a number, not a missing value", {
  x <- as.parttime(c("2019", "2021"))
  missing_numbers <- list(numeric = NA_real_, integer = NA_integer_)

  withr::local_options(warn = 2)
  for (type in names(missing_numbers)) {
    for (op in other_type_cases()$op) {
      expect_error(
        do.call(op, list(x, missing_numbers[[type]])),
        sprintf("'%s' is not defined for \"partial_time\" and \"%s\" objects", op, type),
        fixed = TRUE,
        info = paste("x", op, type)
      )
      expect_error(
        do.call(op, list(missing_numbers[[type]], x)),
        sprintf("'%s' is not defined for \"%s\" and \"partial_time\" objects", op, type),
        fixed = TRUE,
        info = paste(type, op, "x")
      )
    }
  }
})

test_that("any other type on either side is one error that names it", {
  x <- as.parttime(c("2019", "2021"))
  others <- list(
    numeric = 2020,
    integer = 2020L,
    logical = TRUE,
    factor = factor("2020"),
    list = list("2020"),
    difftime = as.difftime(1, units = "days"),
    timespan = as.timespan(as.parttime("2020"))
  )

  # a warning raised on the way is an error here, with a message of its own
  withr::local_options(warn = 2)
  for (type in names(others)) {
    for (op in other_type_cases()$op) {
      expect_error(
        do.call(op, list(x, others[[type]])),
        sprintf("'%s' is not defined for \"partial_time\" and \"%s\" objects", op, type),
        fixed = TRUE,
        info = paste("x", op, type)
      )
      expect_error(
        do.call(op, list(others[[type]], x)),
        sprintf("'%s' is not defined for \"%s\" and \"partial_time\" objects", op, type),
        fixed = TRUE,
        info = paste(type, op, "x")
      )
    }
  }
})
