# One value, as each way of making a partial time takes it.  `tzhour` is the
# offset assumed in these tests unless a case is about the offset.
value <- function(year = NA, month = NA, day = NA, hour = NA, min = NA, sec = NA,
                  tzhour = 0, reason = NA_character_) {
  data.frame(
    year = year, month = month, day = day, hour = hour, min = min, sec = sec,
    tzhour = tzhour, reason = reason
  )
}

# Values that name no real date-time, with the reason the check gives.
invalid_values <- rbind(
  value(2019, 13, reason = "month 13 is not from 1 to 12"),
  value(2019, 0, reason = "month 0 is not from 1 to 12"),
  value(2019, 1, 0, reason = "day 0 is not from 1 to 31"),
  value(2019, 1, 45, reason = "day 45 is not from 1 to 31"),
  value(2019, 1, 32, reason = "day 32 is not from 1 to 31"),
  value(2019, 2, 30, reason = "day 30 is past the end of its month"),
  value(2019, 2, 29, reason = "day 29 is past the end of its month"),
  value(1900, 2, 29, reason = "day 29 is past the end of its month"),
  value(2019, 4, 31, reason = "day 31 is past the end of its month"),
  value(2019, 2, 30, 10, 30, 15, reason = "day 30 is past the end of its month"),
  # February has 29 days in some year, and never 30
  value(NA, 2, 30, reason = "day 30 is past the end of its month"),
  value(NA, 4, 31, reason = "day 31 is past the end of its month"),
  value(2019, 1, 1, 24, reason = "hour 24 is not from 0 to 23"),
  value(2019, 1, 1, 25, reason = "hour 25 is not from 0 to 23"),
  value(2019, 1, 1, -1, reason = "hour -1 is not from 0 to 23"),
  value(2019, 1, 1, 10, 60, reason = "min 60 is not from 0 to 59"),
  value(2019, 1, 1, 10, -1, reason = "min -1 is not from 0 to 59"),
  value(2019, 1, 1, 10, 30, 60, reason = "sec 60 is not from 0 to under 60"),
  value(2019, 1, 1, 10, 30, 61, reason = "sec 61 is not from 0 to under 60"),
  value(2019, 1, 1, 10, 30, -0.5, reason = "sec -0.5 is not from 0 to under 60"),
  value(2019.5, reason = "year 2019.5 is not a whole number"),
  value(2019, 1.5, reason = "month 1.5 is not a whole number"),
  value(2019, 1, 1.5, reason = "day 1.5 is not a whole number"),
  value(2019, 1, 1, 1.5, reason = "hour 1.5 is not a whole number"),
  value(2019, 1, 1, 1, 30.5, reason = "min 30.5 is not a whole number"),
  value(2019, 1, 1, 10, 30, 15, tzhour = 15,
        reason = "UTC offset +15:00 is outside -12:00 to +14:00"),
  value(2019, 1, 1, 10, 30, 15, tzhour = 14.5,
        reason = "UTC offset +14:30 is outside -12:00 to +14:00"),
  value(2019, 1, 1, 10, 30, 15, tzhour = -12.5,
        reason = "UTC offset -12:30 is outside -12:00 to +14:00"),
  # the first field at fault is the one reported
  value(2019, 13, 45, 25, 61, 61, reason = "month 13 is not from 1 to 12")
)

# Values at the edge of what is real, which are kept as they are.
valid_values <- rbind(
  value(2019),
  value(2019, 1),
  value(2019, 12),
  value(2019, 1, 1),
  value(2019, 1, 31),
  value(2019, 12, 31),
  value(2019, 2, 28),
  value(2020, 2, 29),
  value(2000, 2, 29),
  value(2019, 4, 30),
  # an unknown year may be a leap year, and an unknown month may have 31 days
  value(NA, 2, 29),
  value(2019, NA, 31),
  value(NA, NA, 31),
  value(2019, 1, 1, 0, 0, 0),
  value(2019, 1, 1, 23, 59, 59),
  value(2019, 1, 1, 23, 59, 59.999),
  value(2019, 1, 1, 10, 30, 0.25),
  value(2019, 1, 1, NA, 30),
  value(NA, NA, NA, 7, 15),
  value(2019, 1, 1, 10, 30, 15, tzhour = 14),
  value(2019, 1, 1, 10, 30, 15, tzhour = -12),
  value(2019, 1, 1, 10, 30, 15, tzhour = 5.75),
  value(2019, 1, 1, 10, 30, 15, tzhour = -3.5),
  value(2019, 1, 1, 10, 30, 15, tzhour = NA),
  # the year has no range
  value(0, 1, 1),
  value(-44, 3, 15),
  value(10000, 1, 1),
  value(tzhour = NA)
)

# Text and a pattern that hand each field of a value to `as.parttime()`: the
# fields in order with a bar between them, and nothing for an unknown field.
bar_text <- function(v) {
  fields <- unlist(v[field_names])
  paste(ifelse(is.na(fields), "", format(fields, trim = TRUE)), collapse = "|")
}
bar_pattern <- paste0(
  "^", paste0("(?<", field_names, ">[^|]*)", collapse = "\\|"), "$"
)
bar_matrix <- function(x) {
  parsed <- parse_to_parttime_matrix(x, regex = bar_pattern)
  storage.mode(parsed) <- "numeric"
  parsed
}


# Every way of making a partial time from the fields of one value.  Those that
# read text report a refused value as text that did not parse, in the words
# the parsers use.
entry_points <- list(
  "parttime()" = function(v) {
    parttime(v$year, v$month, v$day, v$hour, v$min, v$sec, v$tzhour)
  },
  "as.parttime(matrix)" = function(v) {
    as.parttime(as.matrix(v[field_names]))
  },
  "as.parttime(text, format = pattern)" = function(v) {
    as.parttime(bar_text(v), format = bar_pattern)
  },
  "as.parttime(text, format = function)" = function(v) {
    as.parttime(bar_text(v), format = bar_matrix)
  }
)
reads_text <- grepl("text", names(entry_points), fixed = TRUE)

test_that("every way of making a partial time refuses a value that names no real date-time", {
  withr::local_options(parttime.assume_tz_offset = 0)
  for (e in seq_along(entry_points)) {
    for (i in seq_len(nrow(invalid_values))) {
      v <- invalid_values[i, ]
      info <- paste0(names(entry_points)[e], ": ", bar_text(v))
      warned <- one_line(capture_warnings(x <- entry_points[[e]](v)))

      expect_identical(is.na(x), TRUE, info = info)
      expect_true(all(is.na(fields_of(x))), info = info)
      expect_length(warned, 1L)
      expect_match(
        warned,
        if (reads_text[e]) {
          "Values that name no real date-time were made NA (1 of 1 (100.0%)). "
        } else {
          paste0(
            "Values that name no real date-time were made NA (1 of 1 (100.0%)). ",
            "The first of them: element 1: ", v$reason
          )
        },
        fixed = TRUE,
        info = info
      )
    }
  }
})

test_that("every way of making a partial time keeps a value that is real", {
  withr::local_options(parttime.assume_tz_offset = 0)
  for (e in seq_along(entry_points)) {
    for (i in seq_len(nrow(valid_values))) {
      v <- valid_values[i, ]
      nothing <- all(is.na(v[field_names]))
      # text that holds no field is text that did not parse
      if (reads_text[e] && nothing) next

      info <- paste0(names(entry_points)[e], ": ", bar_text(v))
      expect_silent(x <- entry_points[[e]](v))
      expected <- as.matrix(v[field_names])
      rownames(expected) <- NULL
      # text that states no offset takes the assumed one
      if (reads_text[e] && is.na(v$tzhour)) expected[, "tzhour"] <- 0
      expect_identical(fields_of(x), expected, info = info)
    }
  }
})

test_that("parttime() judges a date as the text parser does", {
  # every day from the 1st to the 32nd of every month of a common year, a leap
  # year and the two kinds of century year
  withr::local_options(parttime.assume_tz_offset = 0)
  dates <- expand.grid(day = 1:32, month = 1:12, year = c(2015, 2016, 1900, 2000))
  text <- sprintf("%04d-%02d-%02d", dates$year, dates$month, dates$day)
  parsed <- is.na(suppressWarnings(as.parttime(text)))
  built <- is.na(suppressWarnings(parttime(dates$year, dates$month, dates$day)))
  expect_identical(built, parsed)

  # and as the calendar does: the last day is one before the first of the next
  # month, by `Date` arithmetic
  first_of_next <- as.Date(sprintf(
    "%04d-%02d-01",
    dates$year + (dates$month == 12), dates$month %% 12 + 1
  ))
  last_day <- as.integer(format(first_of_next - 1, "%d"))
  expect_identical(built, dates$day > last_day)
  # 28, 29, 28 and 29 days of February, and 337 days in the other months
  expect_identical(sum(!built), 365L + 366L + 365L + 366L)
})

test_that("only the invalid values of a vector are made NA, and the message counts them", {
  withr::local_options(parttime.assume_tz_offset = 0)
  warned <- one_line(capture_warnings(
    x <- parttime(c(2019, 2019, 2020, 2019), c(2, 13, 2, 4), c(28, 1, 29, 31))
  ))
  expect_identical(is.na(x), c(FALSE, TRUE, FALSE, TRUE))
  expect_identical(
    fields_of(x)[, c("year", "month", "day")],
    cbind(year = c(2019, NA, 2020, NA), month = c(2, NA, 2, NA), day = c(28, NA, 29, NA))
  )
  expect_identical(
    warned,
    paste0(
      "Values that name no real date-time were made NA (2 of 4 (50.0%)). ",
      "The first of them: element 2: month 13 is not from 1 to 12 ",
      "element 4: day 31 is past the end of its month "
    )
  )

  # five reasons are shown, and the rest are counted
  warned <- one_line(capture_warnings(x <- parttime(2019, 1:20)))
  expect_identical(is.na(x), 1:20 > 12)
  expect_identical(
    warned,
    paste0(
      "Values that name no real date-time were made NA (8 of 20 (40.0%)). ",
      "The first of them: ",
      paste0("element ", 13:17, ": month ", 13:17, " is not from 1 to 12", collapse = " "),
      " ... "
    )
  )
})

test_that("a field that is infinite or NaN is refused", {
  withr::local_options(parttime.assume_tz_offset = 0)
  for (field in field_names) {
    for (bad in c(Inf, -Inf, NaN)) {
      v <- value(2019, 1, 1, 10, 30, 15)
      v[[field]] <- bad
      for (e in which(!reads_text)) {
        info <- paste(names(entry_points)[e], field, bad)
        warned <- one_line(capture_warnings(x <- entry_points[[e]](v)))
        expect_identical(is.na(x), TRUE, info = info)
        expect_length(warned, 1L)
        expect_match(
          warned,
          paste0("element 1: ", field, " ", bad, " is not a finite number"),
          fixed = TRUE,
          info = info
        )
      }
    }
  }
})

test_that("the assumed offset is not judged, whatever it is", {
  # 900 and -780 minutes are +15:00 and -13:00, outside the range a recorded
  # offset may take, and they are the user's to assume
  for (assumed in c(900, -780)) {
    withr::with_options(list(parttime.assume_tz_offset = assumed), {
      expect_silent(x <- parttime(2019, 3, 4))
      expect_identical(unname(fields_of(x)[, "tzhour"]), assumed / 60)
      expect_silent(x <- as.parttime("2019-03-04T10:30"))
      expect_identical(unname(fields_of(x)[, "tzhour"]), assumed / 60)

      # an offset that is not the assumed one is judged: the other of the two
      warned <- capture_warnings(x <- parttime(2019, 3, 4, tzhour = (120 - assumed) / 60))
      expect_identical(is.na(x), TRUE)
      expect_length(warned, 1L)
      expect_silent(x <- parttime(2019, 3, 4, tzhour = 14))
      expect_identical(is.na(x), FALSE)
    })
  }
  withr::with_options(list(parttime.assume_tz_offset = NA), {
    expect_silent(x <- parttime(2019, 3, 4))
    expect_identical(unname(fields_of(x)[, "tzhour"]), NA_real_)
    warned <- capture_warnings(x <- parttime(2019, 3, 4, tzhour = 15))
    expect_identical(is.na(x), TRUE)
    expect_length(warned, 1L)
  })
})

test_that("`on.na` chooses how a refused value is reported", {
  withr::local_options(parttime.assume_tz_offset = 0)
  m <- as.matrix(rbind(value(2019, 2, 28), value(2019, 2, 30))[field_names])
  refused <- paste0(
    "(1 of 2 (50.0%)). The first of them: ",
    "element 2: day 30 is past the end of its month "
  )

  # an error returns nothing, so it does not say a value was made NA
  for (on.na in list("error", stop)) {
    cnd <- tryCatch(as.parttime(m, on.na = on.na), error = identity)
    expect_s3_class(cnd, "error")
    expect_identical(
      one_line(conditionMessage(cnd)),
      paste("Values name no real date-time", refused)
    )
  }
  for (on.na in list("suppress", NULL, identity)) {
    expect_silent(x <- as.parttime(m, on.na = on.na))
    expect_identical(is.na(x), c(FALSE, TRUE))
  }
  for (on.na in list("warning", warning)) {
    warned <- one_line(capture_warnings(x <- as.parttime(m, on.na = on.na)))
    expect_identical(
      warned,
      paste("Values that name no real date-time were made NA", refused)
    )
    expect_identical(is.na(x), c(FALSE, TRUE))
  }
  expect_warning(as.parttime(m), "were made NA")
  expect_error(as.parttime(m, on.na = "loudly"), "Invalid argument passed to `on.na`")

  # text in a custom format that is read and judged impossible is reported
  # as the parsers report it
  expect_error(
    as.parttime(bar_text(value(2019, 2, 30)), format = bar_pattern, on.na = "error"),
    "^Values name no real date-time", class = "parttime_impossible_date"
  )
  expect_silent(
    x <- as.parttime(bar_text(value(2019, 2, 30)), format = bar_pattern, on.na = "suppress")
  )
  expect_identical(is.na(x), TRUE)
})

test_that("a refused value is reported without the internal call it passed through", {
  withr::local_options(parttime.assume_tz_offset = 0)
  m <- as.matrix(value(2019, 2, 30)[field_names])
  text <- bar_text(value(2019, 2, 30))

  expect_null(conditionCall(tryCatch(parttime(2019, 2, 30), warning = identity)))
  expect_null(conditionCall(tryCatch(as.parttime(m), warning = identity)))
  expect_null(conditionCall(tryCatch(as.parttime(m, on.na = "error"), error = identity)))
  expect_null(conditionCall(tryCatch(as.parttime(m, on.na = "loudly"), error = identity)))

  # text, by the parsers and by a custom format
  expect_null(conditionCall(tryCatch(as.parttime("2019-02-30"), warning = identity)))
  expect_null(conditionCall(
    tryCatch(as.parttime("2019-02-30", on.na = "error"), error = identity)
  ))
  expect_null(conditionCall(
    tryCatch(as.parttime(text, format = bar_pattern), warning = identity)
  ))
  expect_null(conditionCall(
    tryCatch(as.parttime(text, format = bar_pattern, on.na = "error"), error = identity)
  ))
})

test_that("no values, one value and a missing value are made without a warning", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_silent(x <- parttime())
  expect_length(x, 0L)
  expect_silent(x <- parttime(NA))
  expect_identical(is.na(x), TRUE)
  expect_silent(x <- parttime(2019))
  expect_identical(unname(fields_of(x)[1, ]), c(2019, NA, NA, NA, NA, NA, 0))
  expect_silent(x <- as.parttime(as.matrix(value()[field_names])[0, , drop = FALSE]))
  expect_length(x, 0L)
})

test_that("a Date and a date-time are made without a warning", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_silent(x <- as.parttime(as.Date(c("2016-02-29", "2019-12-31", NA))))
  expect_identical(is.na(x), c(FALSE, FALSE, TRUE))
  expect_silent(
    x <- as.parttime(as.POSIXct(c("2016-02-29 23:59:59", "2019-12-31 00:00:00"), tz = "UTC"))
  )
  expect_identical(is.na(x), c(FALSE, FALSE))
  expect_silent(
    x <- as.parttime(as.POSIXct("2019-06-15 10:30:15", tz = "Asia/Kathmandu"))
  )
  expect_identical(unname(fields_of(x)[, "tzhour"]), 5.75)
})

test_that("assigning a field still carries over into the next field", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime("2019-03-04T10:30:15")
  x[, "month"] <- 13
  expect_identical(unname(fields_of(x)[1, ]), c(2020, 1, 4, 10, 30, 15, 0))

  x <- as.parttime("2019-03-04T10:30:15")
  x[, "day"] <- 45
  expect_identical(unname(fields_of(x)[1, ]), c(2019, 4, 14, 10, 30, 15, 0))

  x <- as.parttime("2019-12-31T23:30:15")
  x[, "min"] <- 75
  expect_identical(unname(fields_of(x)[1, ]), c(2020, 1, 1, 0, 15, 15, 0))

  # half an hour goes to the minutes, which then pass 60
  x <- as.parttime("2019-03-04T10:30:15")
  x[, "hour"] <- 1.5
  expect_identical(unname(fields_of(x)[1, ]), c(2019, 3, 4, 2, 0, 15, 0))
})

test_that("functions that work on the fields of a value are not stopped by the check", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # the instant is on the next day and in the next year in UTC
  x <- to_gmt(as.parttime("2019-12-31T23:30:00-05:00"))
  expect_identical(unname(fields_of(x)[1, ]), c(2020, 1, 1, 4, 30, 0, 0))

  # the latest day of February is found after 31 is imputed
  x <- impute_time_max(as.parttime(c("2019-02", "2020-02")))
  expect_identical(unname(fields_of(x)[, "day"]), c(28, 29))

  # the end of a span is one past its last field
  expect_identical(
    crayon::strip_style(format(as.timespan(as.parttime("2019-12-31")), quote = FALSE)),
    "[2019-12-31 — 2020-01-01)"
  )
})
