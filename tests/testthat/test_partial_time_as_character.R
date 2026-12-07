# The fields of a value without the row names of the matrix that holds them.
fields_of <- function(x) {
  m <- vctrs::field(x, "pttm_mat")
  rownames(m) <- NULL
  m
}

# Values whose text reads back as the value it was written from.  `datetime` is
# the text without an offset and `offset` the offset the value is given, if
# any.  The default parser reads every row but those with a field missing
# before a known one, which are in the CDISC form and are read by that parser.
# An offset is given only to a time with minutes: the default parser reads it
# after nothing coarser, and the CDISC parser reads none.
round_trip_values <- rbind(
  # every precision from the year to a fraction of a second
  data.frame(datetime = "2019", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03-04", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:00", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15.5", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15.016", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:59.9996", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:00.000001", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T00:00:00", offset = "", parser = "iso8601"),
  data.frame(datetime = "2019-12-31T23:59:59", offset = "", parser = "iso8601"),
  data.frame(datetime = "2016-02-29", offset = "", parser = "iso8601"),
  data.frame(datetime = "0000-01-01", offset = "", parser = "iso8601"),
  data.frame(datetime = "-0044-03-15", offset = "", parser = "iso8601"),
  # offsets: zero, positive, negative, on the half and the quarter hour, and
  # the two ends of the range in use
  data.frame(datetime = "2019-03-04T10:30", offset = "+00:00", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30", offset = "+05:30", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15", offset = "+00:00", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15", offset = "+05:30", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15", offset = "-04:00", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15", offset = "-03:30", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15", offset = "+05:45", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15", offset = "-00:30", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15", offset = "+14:00", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15", offset = "-12:00", parser = "iso8601"),
  data.frame(datetime = "2019-03-04T10:30:15.25", offset = "-09:30", parser = "iso8601"),
  # a field missing before a known one
  data.frame(datetime = "2003---15", offset = "", parser = "cdisc"),
  data.frame(datetime = "--12-15", offset = "", parser = "cdisc"),
  data.frame(datetime = "----15", offset = "", parser = "cdisc"),
  data.frame(datetime = "2003-12-15T-:15", offset = "", parser = "cdisc"),
  data.frame(datetime = "2003-12-15T13:-:17", offset = "", parser = "cdisc"),
  data.frame(datetime = "2003-12-15T-:-:17.5", offset = "", parser = "cdisc"),
  data.frame(datetime = "-----T07:15", offset = "", parser = "cdisc"),
  data.frame(datetime = "2003-12--T13:15:17", offset = "", parser = "cdisc"),
  data.frame(datetime = "2003---15T13:15:17", offset = "", parser = "cdisc"),
  data.frame(datetime = "--12--T13:15:17", offset = "", parser = "cdisc"),
  data.frame(datetime = "--12-15T13:-:17", offset = "", parser = "cdisc")
)

# Each setting of the option, with the offset text that setting assumes and so
# leaves out.
assumed_settings <- list(
  list(option = NULL, assumed = "+00:00"),
  list(option = "+0530", assumed = "+05:30"),
  list(option = NA, assumed = NA_character_)
)

read_text <- function(text, parser) {
  format <- switch(parser, iso8601 = parse_iso8601_datetime, cdisc = parse_cdisc_datetime)
  # the CDISC parser warns that a missing middle field is experimental
  suppressWarnings(as.parttime(text, format = format, on.na = "error"))
}

test_that("as.character() text reads back as the value it was written from", {
  for (setting in assumed_settings) {
    withr::with_options(list(parttime.assume_tz_offset = setting$option), {
      for (i in seq_len(nrow(round_trip_values))) {
        row <- round_trip_values[i, ]
        info <- paste0(row$datetime, row$offset, " assuming ", format(setting$assumed))
        x <- read_text(paste0(row$datetime, row$offset), row$parser)

        # the offset is written unless it is the one assumed
        left_out <- row$offset == "" || identical(row$offset, setting$assumed)
        written <- as.character(x)
        expect_identical(
          written,
          paste0(row$datetime, if (left_out) "" else row$offset),
          info = info
        )

        back <- read_text(written, row$parser)
        expect_true(identical(fields_of(back), fields_of(x)), info = info)
      }
    })
  }
})

test_that("as.character() writes a vector as it writes each of its values", {
  for (setting in assumed_settings) {
    withr::with_options(list(parttime.assume_tz_offset = setting$option), {
      iso <- round_trip_values[round_trip_values$parser == "iso8601", ]
      x <- read_text(c(paste0(iso$datetime, iso$offset), NA), "iso8601")
      written <- as.character(x)
      expect_identical(written, vapply(seq_along(x), function(i) as.character(x[i]), ""))
      expect_identical(written[length(written)], NA_character_)
      expect_true(identical(fields_of(read_text(written, "iso8601")), fields_of(x)))
    }
    )
  }
})

test_that("a missing value is NA_character_ and reads back missing", {
  for (setting in assumed_settings) {
    withr::with_options(list(parttime.assume_tz_offset = setting$option), {
      x <- as.parttime(NA_character_)
      expect_identical(as.character(x), NA_character_)
      expect_true(identical(fields_of(as.parttime(as.character(x))), fields_of(x)))

      # `parttime(NA)` is missing too, and holds the assumed offset where the
      # value read from text holds none
      expect_identical(as.character(parttime(NA)), NA_character_)
      expect_identical(is.na(as.parttime(as.character(parttime(NA)))), TRUE)

      # a missing value among others keeps its place
      x <- as.parttime(c("2019", NA, "2019-03-04T10:30"))
      expect_identical(as.character(x), c("2019", NA, "2019-03-04T10:30"))
    })
  }
})

test_that("as.character() of no values and of one value", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(as.character(as.parttime(character(0))), character(0))
  expect_identical(as.character(as.parttime("2019-03-04")), "2019-03-04")
  expect_identical(as.character(as.parttime(c(NA, NA))), c(NA_character_, NA_character_))
})

test_that("every offset in use reads back from as.character() text", {
  # every quarter hour from -12:00 to +14:00
  offsets <- seq(-12, 14, by = 0.25)
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- parttime(2015, 4, 13, 8, 30, 15, tzhour = offsets)
  written <- as.character(x)
  expect_identical(
    written[offsets %in% c(-12, -3.5, 0, 5.75, 14)],
    c("2015-04-13T08:30:15-12:00", "2015-04-13T08:30:15-03:30", "2015-04-13T08:30:15",
      "2015-04-13T08:30:15+05:45", "2015-04-13T08:30:15+14:00")
  )
  expect_true(identical(fields_of(as.parttime(written)), fields_of(x)))
})

test_that("seconds are written with the digits that read back the same number", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # 0.1 + 0.2 and 1 / 3 need seventeen significant digits
  seconds <- c(0, 7, 7.5, 0.25, 59.9996, 1e-5, 0.1 + 0.2, 1 / 3, 59.99999999999999)
  x <- parttime(2019, 3, 4, 10, 30, seconds)
  written <- as.character(x)
  expect_identical(
    written,
    paste0(
      "2019-03-04T10:30:",
      c("00", "07", "07.5", "00.25", "59.9996", "00.00001", "00.30000000000000004",
        "00.33333333333333331", "59.999999999999993")
    )
  )
  expect_identical(unname(fields_of(as.parttime(written))[, "sec"]), seconds)
})

test_that("as.character() and format() write an offset for the same values", {
  # the offset each text ends with, or "" when it has none
  offset_of <- function(text) {
    found <- regmatches(text, regexpr("[+-][0-9]{2}:[0-9]{2}$", text))
    if (length(found)) found else ""
  }
  text <- c(
    "2019-03-04T10:30", "2019-03-04T10:30Z", "2019-03-04T10:30+05:30",
    "2019-03-04T10:30-04:00", "2019-03-04T10:30:15+05:45"
  )
  expected <- list(
    c("", "", "+05:30", "-04:00", "+05:45"),
    c("", "+00:00", "", "-04:00", "+05:45"),
    c("", "+00:00", "+05:30", "-04:00", "+05:45")
  )
  for (i in seq_along(assumed_settings)) {
    withr::with_options(list(parttime.assume_tz_offset = assumed_settings[[i]]$option), {
      x <- as.parttime(text)
      written <- vapply(as.character(x), offset_of, "", USE.NAMES = FALSE)
      shown <- vapply(
        crayon::strip_style(format(x, quote = FALSE)), offset_of, "",
        USE.NAMES = FALSE
      )
      expect_identical(written, expected[[i]])
      expect_identical(shown, expected[[i]])
    })
  }
})

test_that("the offset is written to the minute, and left out when it rounds to the assumed one", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # 0.008 of an hour is 0.48 of a minute and 0.009 of an hour is 0.54
  x <- parttime(2015, 4, 13, 8, 30, 0, tzhour = c(-1e-9, -0.008, -0.009, 0.008, 0.009))
  expect_identical(
    as.character(x),
    c("2015-04-13T08:30:00", "2015-04-13T08:30:00", "2015-04-13T08:30:00-00:01",
      "2015-04-13T08:30:00", "2015-04-13T08:30:00+00:01")
  )
})

test_that("values no parser reads back are still written in full", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # an offset beside a date, and beside a time that stops at the hour
  expect_identical(as.character(parttime(2019, 3, 4, tzhour = 5.5)), "2019-03-04+05:30")
  expect_identical(as.character(parttime(2019, tzhour = -4)), "2019-04:00")
  expect_identical(as.character(parttime(2019, 3, 4, 10, tzhour = 5.5)), "2019-03-04T10+05:30")
  # an unknown offset has no text, and reads back as the assumed one
  x <- parttime(2019, 3, 4, 10, 30, tzhour = NA)
  expect_identical(as.character(x), "2019-03-04T10:30")
  expect_identical(unname(fields_of(as.parttime(as.character(x)))[, "tzhour"]), 0)
})

test_that("a fraction in a field other than the seconds is an error", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2019-03-04T10:30", "2019-03-04T10:30"))
  x[2, "hour", reflow = FALSE] <- 1.5
  expect_error(
    as.character(x),
    "A partial_time with a fractional \"hour\" cannot be written as text",
    fixed = TRUE
  )
  x[1, "min", reflow = FALSE] <- 30.25
  expect_error(as.character(x), "a fractional \"hour\" and \"min\" cannot", fixed = TRUE)
})

test_that("paste() and write.csv() write what as.character() writes", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2019", "2019-03-04T10:30:15.5", "2019-03-04T10:30+05:30", NA))
  expect_identical(
    paste(x),
    c("2019", "2019-03-04T10:30:15.5", "2019-03-04T10:30+05:30", "NA")
  )
  expect_identical(paste0("at ", x[2]), "at 2019-03-04T10:30:15.5")

  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(id = 1:4, t = as.character(x)), path, row.names = FALSE)
  back <- utils::read.csv(path, colClasses = c("integer", "character"), na.strings = "NA")
  expect_identical(back$t, as.character(x))
  expect_true(identical(fields_of(as.parttime(back$t)), fields_of(x)))
})
