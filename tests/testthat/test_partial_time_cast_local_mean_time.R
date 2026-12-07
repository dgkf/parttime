# Date-times in the local mean time of a zone that was further from UTC than any
# offset in use today.  `z` is the offset the time zone database gives, to the
# minute, and `seconds` the rest of it: Manila was 15:56:08 behind UTC until
# 1845 and Juneau 15:02:19 ahead until 1867.
local_mean_times <- rbind(
  data.frame(
    zone = "Asia/Manila", clock = "1800-01-01 12:00:00", year = 1800,
    z = "-1556", minutes = -956, seconds = -8
  ),
  data.frame(
    zone = "America/Juneau", clock = "1850-01-01 12:00:00", year = 1850,
    z = "+1502", minutes = 902, seconds = 19
  )
)

# The date-time of one row, or a skip where the system does not know the zone
# or its local mean time.
local_mean_time <- function(case) {
  skip_if_not(case$zone %in% OlsonNames(), paste("the system has no zone", case$zone))
  ct <- as.POSIXct(case$clock, tz = case$zone)
  skip_if_not(
    identical(format(ct, "%z"), case$z),
    paste("the system has no local mean time for", case$zone)
  )
  ct
}

test_that("a date-time in Manila's local mean time keeps the offset it has", {
  withr::local_options(parttime.assume_tz_offset = 0)
  case <- local_mean_times[1, ]
  ct <- local_mean_time(case)

  expect_silent(x <- as.parttime(ct))
  expect_identical(is.na(x), FALSE)
  expect_identical(
    unname(fields_of(x)[1, ]),
    c(case$year, 1, 1, 12, 0, 0, case$minutes / 60)
  )
  expect_silent(lt <- as.parttime(as.POSIXlt(ct)))
  expect_identical(fields_of(lt), fields_of(x))
})

test_that("a date-time in Juneau's local mean time keeps the offset it has", {
  withr::local_options(parttime.assume_tz_offset = 0)
  case <- local_mean_times[2, ]
  ct <- local_mean_time(case)

  expect_silent(x <- as.parttime(ct))
  expect_identical(is.na(x), FALSE)
  expect_identical(
    unname(fields_of(x)[1, ]),
    c(case$year, 1, 1, 12, 0, 0, case$minutes / 60)
  )
  expect_silent(lt <- as.parttime(as.POSIXlt(ct)))
  expect_identical(fields_of(lt), fields_of(x))
})

test_that("a value in local mean time converts back to its instant, to the minute of its offset", {
  withr::local_options(parttime.assume_tz_offset = 0)
  for (i in seq_len(nrow(local_mean_times))) {
    case <- local_mean_times[i, ]
    ct <- local_mean_time(case)
    x <- as.parttime(ct)

    # the offset is read to the minute, so the instant is out by its seconds
    expect_silent(back <- as.POSIXct(x))
    expect_identical(as.numeric(back) - as.numeric(ct), case$seconds, info = case$zone)
    expect_silent(back <- as.POSIXlt(x))
    expect_identical(
      as.numeric(as.POSIXct(back)) - as.numeric(ct), case$seconds,
      info = case$zone
    )
    expect_identical(as.double(x) - as.numeric(ct), case$seconds, info = case$zone)
  }
})

test_that("the parts of a date-time in local mean time can still be marked missing", {
  withr::local_options(parttime.assume_tz_offset = 0)
  case <- local_mean_times[2, ]
  ct <- local_mean_time(case)

  expect_silent(x <- as.parttime(ct, missing_tz = TRUE))
  expect_identical(unname(fields_of(x)[1, ]), c(case$year, 1, 1, 12, 0, 0, NA))
  expect_silent(x <- as.parttime(ct, missing_second = TRUE))
  expect_identical(
    unname(fields_of(x)[1, ]),
    c(case$year, 1, 1, 12, 0, NA, case$minutes / 60)
  )
})

test_that("the same offset written by a user is still refused", {
  withr::local_options(parttime.assume_tz_offset = 0)
  for (i in seq_len(nrow(local_mean_times))) {
    case <- local_mean_times[i, ]
    warned <- one_line(capture_warnings(
      x <- parttime(case$year, 1, 1, 12, 0, 0, tzhour = case$minutes / 60)
    ))
    expect_identical(is.na(x), TRUE, info = case$zone)
    expect_length(warned, 1L)
    expect_match(
      warned,
      paste0(
        "element 1: UTC offset ", substr(case$z, 1, 3), ":", substr(case$z, 4, 5),
        " is outside -12:00 to +14:00"
      ),
      fixed = TRUE,
      info = case$zone
    )
  }
})

test_that("a date-time is still checked in its other fields", {
  # only the range of the offset is left to the time zone database
  fields <- field_matrix_of(2019, 2, 30, 10, 30, 15, 15)
  reason <- invalid_datetime_reason(fields, judge_offset = FALSE)
  expect_identical(reason, "day 30 is past the end of its month")
  expect_identical(
    invalid_datetime_reason(field_matrix_of(2019, 2, 28, 10, 30, 15, 15), judge_offset = FALSE),
    NA_character_
  )
  expect_identical(
    invalid_datetime_reason(field_matrix_of(2019, 2, 28, 10, 30, 15, 15)),
    "UTC offset +15:00 is outside -12:00 to +14:00"
  )
})

test_that("no date-times and a missing date-time cast without a warning", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_silent(x <- as.parttime(as.POSIXct(character(0), tz = "UTC")))
  expect_length(x, 0L)
  expect_silent(x <- as.parttime(as.POSIXct(NA, tz = "UTC")))
  expect_identical(is.na(x), TRUE)
  expect_true(all(is.na(fields_of(x))))
})
