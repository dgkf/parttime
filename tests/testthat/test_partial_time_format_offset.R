plain <- function(x, ...) crayon::strip_style(format(x, ..., quote = FALSE))

test_that("format() writes an offset with one sign and its own hour and minute", {
  cases <- c(
    "2024-03-10T08:00-04:00" = "2024-03-10 08:00-04:00",
    "2024-03-10T08:00-05:30" = "2024-03-10 08:00-05:30",
    "2024-03-10T08:00-03:30" = "2024-03-10 08:00-03:30",
    "2024-03-10T08:00-00:30" = "2024-03-10 08:00-00:30",
    "2024-03-10T08:00-12:00" = "2024-03-10 08:00-12:00",
    "2024-03-10T08:00+05:30" = "2024-03-10 08:00+05:30",
    "2024-03-10T08:00+05:45" = "2024-03-10 08:00+05:45",  # Nepal
    "2024-03-10T08:00+14:00" = "2024-03-10 08:00+14:00",
    # twenty minutes is not an exact fraction of an hour in binary
    "2024-03-10T08:00+05:20" = "2024-03-10 08:00+05:20",
    "2024-03-10T08:00-05:20" = "2024-03-10 08:00-05:20",
    "2024-03-10T08:00:15.250-09:30" = "2024-03-10 08:00:15.250-09:30"
  )
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(plain(as.parttime(names(cases))), unname(cases))
    # one at a time, so that no value owes its text to its neighbours
    for (i in seq_along(cases)) {
      expect_equal(plain(as.parttime(names(cases)[i])), cases[[i]])
    }
  })
})

test_that("format() writes a zero offset as +00:00 when asked for it", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2024-03-10T08:00+00:00", "2024-03-10T08:00Z", "2024-03-10T08:00"))
    expect_equal(plain(x, tz = TRUE), rep("2024-03-10 08:00+00:00", 3))
    # an offset equal to the assumed one is still left out by default
    expect_equal(plain(x), rep("2024-03-10 08:00", 3))
  })
})

test_that("an offset that rounds to zero is written as zero, with a plus", {
  # The text holds whole minutes.  0.008 of an hour is 0.48 of a minute and
  # rounds to none; 0.009 of an hour is 0.54 of a minute and rounds to one.
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- parttime(2015, 4, 13, 8, 30, 0, tzhour = c(-1e-9, -0.008, -0.009, 0.008, 0.009))
    expect_equal(
      plain(x, tz = TRUE),
      c("2015-04-13 08:30:00+00:00", "2015-04-13 08:30:00+00:00",
        "2015-04-13 08:30:00-00:01", "2015-04-13 08:30:00+00:00",
        "2015-04-13 08:30:00+00:01")
    )
    expect_equal(
      as.character(x),
      c("2015-04-13T08:30:00", "2015-04-13T08:30:00",
        "2015-04-13T08:30:00-00:01", "2015-04-13T08:30:00",
        "2015-04-13T08:30:00+00:01")
    )
    for (i in seq_along(x)) {
      expect_equal(plain(x[i], tz = TRUE), plain(x, tz = TRUE)[i])
    }
  })
})

test_that("format() handles a vector mixing offsets and missing values", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c(
      "2024-03-10T08:00-04:00", NA, "2024-03-10T08:00+05:45", "2024-03-10T08:00",
      "2024-03-10T08:00-05:30", "2024"
    ))
    expect_equal(
      plain(x),
      c("2024-03-10 08:00-04:00", "NA", "2024-03-10 08:00+05:45",
        "2024-03-10 08:00", "2024-03-10 08:00-05:30", "2024")
    )
    expect_equal(
      plain(x, tz = FALSE),
      c("2024-03-10 08:00", "NA", "2024-03-10 08:00", "2024-03-10 08:00",
        "2024-03-10 08:00", "2024")
    )
    expect_equal(format(as.parttime(character(0))), character(0))
  })
})

test_that("format() leaves out a negative assumed offset and a missing one", {
  withr::with_options(list(parttime.assume_tz_offset = -240), {
    x <- as.parttime(c("2024-03-10T08:00", "2024-03-10T08:00-04:00", "2024-03-10T08:00+02:00"))
    expect_equal(
      plain(x),
      c("2024-03-10 08:00", "2024-03-10 08:00", "2024-03-10 08:00+02:00")
    )
    expect_equal(
      plain(x, tz = TRUE),
      c("2024-03-10 08:00-04:00", "2024-03-10 08:00-04:00", "2024-03-10 08:00+02:00")
    )
  })

  withr::with_options(list(parttime.assume_tz_offset = NA), {
    x <- as.parttime(c("2024-03-10T08:00", "2024-03-10T08:00-04:00", "2024-03-10T08:00Z"))
    expect_equal(
      plain(x),
      c("2024-03-10 08:00", "2024-03-10 08:00-04:00", "2024-03-10 08:00+00:00")
    )
  })
})

test_that("format() writes an offset whatever the other elements hold", {
  # each case is one vector whose elements all have the same offset, which is
  # not the assumed one, so leaving it out would change what the text denotes
  cases <- rbind(
    data.frame(assumed = -240, text = "2024-03-10T08:00Z", expected = "2024-03-10 08:00+00:00"),
    data.frame(assumed = NA, text = "2024-03-10T08:00Z", expected = "2024-03-10 08:00+00:00"),
    data.frame(assumed = 0, text = "2024-03-10T08:00+05:30", expected = "2024-03-10 08:00+05:30"),
    data.frame(assumed = 330, text = "2024-03-10T08:00+05:30", expected = "2024-03-10 08:00")
  )
  for (i in seq_len(nrow(cases))) {
    withr::with_options(list(parttime.assume_tz_offset = cases$assumed[i]), {
      one <- as.parttime(cases$text[i])
      expect_identical(plain(one), cases$expected[i])
      expect_identical(plain(c(one, one)), rep(cases$expected[i], 2))
      expect_identical(
        plain(as.timespan(one)),
        sprintf("[%s \u2014 %s)", cases$expected[i], sub("08:00", "08:01", cases$expected[i]))
      )
    })
  }
})

test_that("print() and a timespan show the same offset text", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2024-03-10T08:00-04:00", "2024-03-10T08:00-05:30", "2024-03-10T08:00+05:45"))
    printed <- crayon::strip_style(capture.output(print(x)))
    expect_true(any(grepl("\"2024-03-10 08:00-04:00\"", printed, fixed = TRUE)))
    expect_true(any(grepl("\"2024-03-10 08:00-05:30\"", printed, fixed = TRUE)))
    expect_false(any(grepl("+-", printed, fixed = TRUE)))

    expect_equal(
      plain(as.timespan(x)),
      c("[2024-03-10 08:00-04:00 — 2024-03-10 08:01-04:00)",
        "[2024-03-10 08:00-05:30 — 2024-03-10 08:01-05:30)",
        "[2024-03-10 08:00+05:45 — 2024-03-10 08:01+05:45)")
    )
  })
})

test_that("format() text reads back as the same value for every offset", {
  # every quarter hour from -12:00 to +14:00, which covers each offset in use
  offsets <- seq(-12, 14, by = 0.25)
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- parttime(2015, 4, 13, 8, 30, 15, tzhour = offsets)
    back <- as.parttime(plain(x))
    expect_equal(unname(back[, "tzhour"]), offsets)
    expect_equal(unname(as.matrix(back)), unname(as.matrix(x)))

    back <- as.parttime(plain(x, tz = TRUE))
    expect_equal(unname(as.matrix(back)), unname(as.matrix(x)))

    # one at a time, which is how a value alone on a line would be read
    for (i in seq_along(offsets)) {
      expect_equal(unname(as.parttime(plain(x[i]))[, "tzhour"]), offsets[i])
    }
  })
})

test_that("as.character() writes an offset with one sign and its own hour and minute", {
  cases <- c(
    "2024-03-10T08:00:00-04:00" = "2024-03-10T08:00:00-04:00",
    "2024-03-10T08:00:00-05:30" = "2024-03-10T08:00:00-05:30",
    "2024-03-10T08:00:00-03:30" = "2024-03-10T08:00:00-03:30",
    "2024-03-10T08:00:00-00:30" = "2024-03-10T08:00:00-00:30",
    "2024-03-10T08:00:00+05:30" = "2024-03-10T08:00:00+05:30",
    "2024-03-10T08:00:00+05:45" = "2024-03-10T08:00:00+05:45",
    "2024-03-10T08:00:00+05:20" = "2024-03-10T08:00:00+05:20",
    "2024-03-10T08:00:00Z"      = "2024-03-10T08:00:00",
    "2024-03-10T08:00:15.250-09:30" = "2024-03-10T08:00:15.25-09:30",
    "2024-03-10"                = "2024-03-10"
  )
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(as.character(as.parttime(names(cases))), unname(cases))
    for (i in seq_along(cases)) {
      expect_equal(as.character(as.parttime(names(cases)[i])), cases[[i]])
    }
  })
})

test_that("as.character() handles missing values, a missing offset and length 0", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2024-03-10T08:00:00-04:00", NA, "2024-03-10T08:00:00+05:45"))
    expect_equal(
      as.character(x),
      c("2024-03-10T08:00:00-04:00", NA, "2024-03-10T08:00:00+05:45")
    )
    expect_equal(as.character(as.parttime(character(0))), character(0))
  })

  withr::with_options(list(parttime.assume_tz_offset = NA), {
    x <- as.parttime(c("2024-03-10T08:00:00", "2024-03-10T08:00:00-04:00"))
    expect_equal(
      as.character(x),
      c("2024-03-10T08:00:00", "2024-03-10T08:00:00-04:00")
    )
  })
})

test_that("tz_offset_text() writes a sign, the hours and the minutes", {
  cases <- rbind(
    data.frame(tzhour = 0, expected = "+00:00"),
    data.frame(tzhour = 5.5, expected = "+05:30"),
    data.frame(tzhour = -4, expected = "-04:00"),
    data.frame(tzhour = -0.5, expected = "-00:30"),
    data.frame(tzhour = -5.75, expected = "-05:45"),
    data.frame(tzhour = 14, expected = "+14:00"),
    data.frame(tzhour = -12, expected = "-12:00"),
    # rounds to no minutes, so it is not behind UTC
    data.frame(tzhour = -1e-9, expected = "+00:00")
  )
  expect_identical(tz_offset_text(cases$tzhour, sep = ":"), cases$expected)
  for (i in seq_len(nrow(cases))) {
    expect_identical(tz_offset_text(cases$tzhour[i], sep = ":"), cases$expected[i])
  }
  expect_identical(tz_offset_text(c(5.5, -4), sep = ""), c("+0530", "-0400"))
  expect_identical(tz_offset_text(numeric(0), sep = ":"), character(0))
  expect_identical(tz_offset_text(numeric(0), sep = ""), character(0))
})

test_that("tz_offset_text() has no text for an unknown offset", {
  expect_identical(tz_offset_text(NA_real_, sep = ":"), NA_character_)
  expect_identical(tz_offset_text(NA_real_, sep = ""), NA_character_)
  expect_identical(
    tz_offset_text(c(5.5, NA, -4, NA), sep = ":"),
    c("+05:30", NA, "-04:00", NA)
  )
  expect_identical(tz_offset_text(c(NA_real_, NA_real_), sep = ":"), c(NA_character_, NA_character_))

  # the callers that hand over an unknown offset write nothing for it
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- parttime(2020, 3, 4, 10, 30, tzhour = c(5.5, NA, 0))
  expect_identical(
    as.character(x),
    c("2020-03-04T10:30+05:30", "2020-03-04T10:30", "2020-03-04T10:30")
  )
  expect_identical(
    crayon::strip_style(format(x, quote = FALSE)),
    c("2020-03-04 10:30+05:30", "2020-03-04 10:30", "2020-03-04 10:30")
  )
  expect_identical(
    crayon::strip_style(format(x, tz = TRUE, quote = FALSE)),
    c("2020-03-04 10:30+05:30", "2020-03-04 10:30", "2020-03-04 10:30+00:00")
  )
  # a day past the end of its month with no offset to judge
  fields <- field_matrix_of(2019, 2, 30, 10, 30, 15, NA)
  expect_identical(invalid_datetime_reason(fields), "day 30 is past the end of its month")
})

test_that("format() leaves out the assumed offset for every whole minute", {
  # every offset from -12:00 to +14:00; 48 of them, such as -511 minutes, do
  # not come back exactly from hours
  assumed <- -720:840
  # the offset in hours that a value takes from each assumed offset
  x <- parttime(2024, 3, 10, 8, 0, tzhour = assumed / 60)
  text <- character(length(assumed))
  for (i in seq_along(assumed)) {
    withr::with_options(list(parttime.assume_tz_offset = assumed[i]), {
      text[i] <- plain(x[i])
    })
  }
  expect_identical(assumed[text != "2024-03-10 08:00"], integer(0))
  expect_identical(unique(text), "2024-03-10 08:00")

  withr::with_options(list(parttime.assume_tz_offset = -511), {
    x <- as.parttime(c("2024-03-10T08:00", "2024-03-10T08:00-08:31", "2024-03-10T08:00-08:30"))
    expect_identical(
      plain(x),
      c("2024-03-10 08:00", "2024-03-10 08:00", "2024-03-10 08:00-08:30")
    )
  })
})

test_that("format() takes tz only as a single TRUE or FALSE", {
  x <- as.parttime(c("2020-01-01T10:20:30+05:30", NA, "2020-01-01T10:20:30Z"))
  for (bad in list(NA, "yes", logical(0), c(TRUE, FALSE), 1)) {
    expect_error(format(x, tz = bad), class = "parttime_invalid_argument")
  }
  expect_error(format(as.timespan(x[1]), tz = NA), class = "parttime_invalid_argument")
  expect_identical(
    format(x, tz = TRUE, quote = FALSE),
    c("2020-01-01 10:20:30+05:30", "NA", "2020-01-01 10:20:30+00:00")
  )
})
