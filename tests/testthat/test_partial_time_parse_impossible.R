parsers <- list(iso8601 = parse_iso8601_datetime, cdisc = parse_cdisc_datetime)

# Which values a parser gives back as missing, without the warning that says so.
refused <- function(x, format) {
  unname(is.na(suppressWarnings(as.parttime(x, format = format))))
}

fields <- function(x, format) {
  unname(as.matrix(suppressWarnings(as.parttime(x, format = format))))
}

test_that("every month ends where the calendar ends it", {
  # 2015 is a common year and 2016 a leap year; 1900 and 2000 are the century
  # years that are not and are.  The last day comes from `Date` arithmetic, so
  # it does not share the parsers' own month lengths.
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    for (year in c(2015, 2016, 1900, 2000)) {
      first <- as.Date(sprintf("%04d-%02d-01", year, 1:12))
      last <- as.integer(format(
        as.Date(sprintf("%04d-%02d-01", year + (1:12 == 12), 1:12 %% 12 + 1)) - 1,
        "%d"
      ))
      on_last <- sprintf("%s-%02d", format(first, "%Y-%m"), last)
      past_last <- sprintf("%s-%02d", format(first, "%Y-%m"), last + 1)
      for (parser in parsers) {
        expect_equal(refused(on_last, parser), rep(FALSE, 12))
        expect_equal(fields(on_last, parser)[, 3], last)
        expect_equal(refused(past_last, parser), rep(TRUE, 12))
      }
    }
  })
})

test_that("a day its month does not have is not parsed", {
  impossible <- c(
    "2015-02-30", "2015-02-31", "2015-02-29", "1900-02-29", "2015-04-31",
    "2015-06-31", "2015-09-31", "2015-11-31", "2015-02-30T10:30:15"
  )
  real <- c(
    "2015-02-28", "2016-02-29", "2000-02-29", "2015-04-30", "2015-01-31",
    "2015-12-31", "2016-02-29T10:30:15"
  )
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    for (parser in parsers) {
      expect_equal(refused(impossible, parser), rep(TRUE, length(impossible)))
      expect_equal(refused(real, parser), rep(FALSE, length(real)))
      expect_equal(fields(real, parser)[, 3], c(28, 29, 29, 30, 31, 31, 29))
    }
    # the form without separators is read by the same rule
    expect_equal(
      refused(c("20150230", "20160229"), parse_iso8601_datetime),
      c(TRUE, FALSE)
    )
  })
})

test_that("an impossible value is reported through `on.na`", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_warning(
      x <- as.parttime(c("2015-02-28", "2015-02-30", NA)),
      "Values that name no real date-time were made NA (1 of 3", fixed = TRUE
    )
    expect_warning(as.parttime("2015-02-30"), class = "parttime_impossible_date")
    expect_equal(unname(is.na(x)), c(FALSE, TRUE, TRUE))
    expect_warning(as.parttime("2015-02-30"), "'2015-02-30'", fixed = TRUE)
    expect_error(
      as.parttime("2015-02-30", on.na = "error"),
      "^Values name no real date-time", class = "parttime_impossible_date"
    )
    # an hour of 24 is not read, so it is a parse failure
    expect_error(
      as.parttime("2015-04-13T24:00", format = parse_cdisc_datetime, on.na = "error"),
      "could not be parsed", class = "parttime_parse_failure"
    )
    # nothing is reported for values that are real, or were missing already
    expect_silent(as.parttime(c("2016-02-29", NA), on.na = "error"))
  })
})

test_that("every refused value is silent when `on.na` asks for silence", {
  iso <- c(
    "2015-02-30", "2015-366", "2015-04-13T", "2015-04-13T10:30+15:00",
    "2015-04-13T24:00"
  )
  cdisc <- c("2015-02-30", "--02-30", "2015-04-13T", "2015-04-13T24:00")
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    for (on.na in list("suppress", NULL)) {
      expect_silent(x <- as.parttime(iso, on.na = on.na))
      expect_equal(unname(is.na(x)), rep(TRUE, length(iso)))
      expect_silent(
        x <- as.parttime(cdisc, format = parse_cdisc_datetime, on.na = on.na)
      )
      expect_equal(unname(is.na(x)), rep(TRUE, length(cdisc)))
    }
  })
})

test_that("day 366 of a common year is reported once, through `on.na`", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    reported <- capture_warnings(x <- as.parttime("2015-366"))
    expect_equal(length(reported), 1L)
    expect_match(reported, "name no real date-time")
    expect_true(is.na(x))

    reported <- capture_warnings(
      expect_error(as.parttime("2015-366", on.na = "error"), class = "parttime_impossible_date")
    )
    expect_equal(length(reported), 0L)

    expect_silent(m <- parse_iso8601_datetime("2015-366"))
    expect_true(all(is.na(m)))
    expect_silent(as.parttime("2016-366", on.na = "error"))
  })
})

test_that("the parsers themselves return a missing row", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_true(all(is.na(parse_iso8601_datetime("2015-02-30"))))
    expect_true(all(is.na(parse_cdisc_datetime("2015-02-30"))))
    expect_true(all(is.na(parse_cdisc_datetime("2015-04-13T24:00"))))
    expect_true(all(is.na(parse_cdisc_datetime("2015-04-13T"))))
    expect_true(all(is.na(parse_iso8601_datetime("2015-04-13T"))))
  })
})

test_that("a month or day outside the calendar is not parsed", {
  x <- c("2015-00-13", "2015-13-13", "2015-04-00", "2015-04-32")
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    for (parser in parsers) {
      expect_equal(refused(x, parser), rep(TRUE, 4))
    }
  })
})

test_that("a time outside the clock is not parsed", {
  # 24:00 is refused rather than read as the midnight that ends the day, and a
  # leap second is refused because no component can hold a sixty-first second.
  x <- c(
    "2015-04-13T24:00", "2015-04-13T24:00:00", "2015-04-13T24",
    "2015-04-13T24:30", "2015-04-13T25:00", "2015-04-13T10:60",
    "2015-04-13T10:30:60", "2015-04-13T23:59:60", "2015-04-13T10:30:61"
  )
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    for (parser in parsers) {
      expect_equal(refused(x, parser), rep(TRUE, length(x)))
    }
    expect_equal(refused("20150413T2400", parse_iso8601_datetime), TRUE)
    expect_equal(refused("2015-04-13T2400", parse_cdisc_datetime), TRUE)

    # the last moments of the day are still read
    for (parser in parsers) {
      expect_equal(
        fields(c("2015-04-13T23:59:59", "2015-04-13T00:00:00"), parser)[, 4:6],
        rbind(c(23, 59, 59), c(0, 0, 0))
      )
    }
  })
})

test_that("a dangling separator or trailing text is not parsed", {
  x <- c(
    "2015-04-13T", "2015-04-13-", "2015-04-", "2015-", "2015-04-13T10:",
    "2015-04-13T10:30:", "2015-04-13T10:30+", "2015-04-13x",
    "2015-04-13 junk", "2015-04-13T10:30Zjunk"
  )
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    for (parser in parsers) {
      expect_equal(refused(x, parser), rep(TRUE, length(x)))
    }
    # a `T` followed only by an offset announces a time and gives none
    expect_equal(
      refused(
        c("2015-04-13TZ", "2015-04-13T+05", "2015-04-13T+05:00"),
        parse_iso8601_datetime
      ),
      c(TRUE, TRUE, TRUE)
    )
  })
})

test_that("a UTC offset outside -12:00 to +14:00 is not parsed", {
  beyond <- c(
    "2015-04-13T10:30+14:30", "2015-04-13T10:30+15:00", "2015-04-13T10:30+23:59",
    "2015-04-13T10:30-12:30", "2015-04-13T10:30-13:00", "2015-04-13T10:30+24:00",
    "2015-04-13T10:30+05:60", "20150413T1030+1401", "20150413T1030-1201"
  )
  within <- c(
    "2015-04-13T10:30+14:00", "2015-04-13T10:30-12:00", "2015-04-13T10:30+00:00",
    "2015-04-13T10:30Z", "2015-04-13T10:30+05:45", "2015-04-13T10:30-03:30",
    "2015-04-13T10:30-05", "20150413T1030+1400", "20150413T1030-1200"
  )
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(refused(beyond, parse_iso8601_datetime), rep(TRUE, length(beyond)))
    expect_equal(refused(within, parse_iso8601_datetime), rep(FALSE, length(within)))
    expect_equal(
      fields(within, parse_iso8601_datetime)[, 7],
      c(14, -12, 0, 0, 5.75, -3.5, -5, 14, -12)
    )
  })
})

test_that("only an offset the text states is judged, never the assumed one", {
  # 900 and -780 minutes are +15:00 and -13:00, outside the range a stated
  # offset may take, and they are the user's to assume.
  unstated <- c("2015-04-13", "2015-04-13T08:00", "2015-02-30")
  stated <- c(
    "2015-04-13T08:00+15:00", "2015-04-13T08:00-13:00",
    "2015-04-13T08:00+14:00", "2015-04-13T08:00-12:00"
  )
  for (assumed in list(900, -780, NA, 0)) {
    withr::with_options(list(parttime.assume_tz_offset = assumed), {
      for (parser in parsers) {
        expect_equal(refused(unstated, parser), c(FALSE, FALSE, TRUE))
        expect_equal(fields(unstated[1:2], parser)[, 3], c(13, 13))
        expect_equal(fields(unstated[1:2], parser)[, 7], rep(assumed / 60, 2))
      }
      expect_equal(
        refused(stated, parse_iso8601_datetime),
        c(TRUE, TRUE, FALSE, FALSE)
      )
      expect_equal(fields(stated[3:4], parse_iso8601_datetime)[, 7], c(14, -12))
    })
  }
})

test_that("a day of the year its year does not have is not parsed", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(
      refused(c("2015-366", "2016-366", "2015-365", "2015-000"), parse_iso8601_datetime),
      c(TRUE, FALSE, FALSE, TRUE)
    )
    # 1900 is not a leap year and 2000 is
    expect_equal(
      refused(c("1900-366", "2000-366"), parse_iso8601_datetime),
      c(TRUE, FALSE)
    )
    # day 60 is 29 February in a leap year and 1 March otherwise
    expect_equal(
      fields(
        c("2016-366", "2015-365", "2015-001", "2016-060", "2015-060"),
        parse_iso8601_datetime
      )[, 1:3],
      rbind(c(2016, 12, 31), c(2015, 12, 31), c(2015, 1, 1), c(2016, 2, 29), c(2015, 3, 1))
    )
  })
})

test_that("an unknown year or month allows whatever it could be", {
  # February has 29 days in some year and no month has more than 31, so only a
  # day past those is impossible once the year or the month is unknown.
  x <- c(
    "--02-29", "--02-30", "--02-31", "--04-30", "--04-31", "--01-31",
    "2015---31", "2015---29", "----31"
  )
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(
      refused(x, parse_cdisc_datetime),
      c(FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE)
    )
    expect_equal(
      fields(c("--02-29", "2015---31"), parse_cdisc_datetime)[, 1:3],
      rbind(c(NA, 2, 29), c(2015, NA, 31))
    )
  })
})

test_that("valid partial CDISC values are parsed as before", {
  x <- c(
    "2015", "2015-04", "2015---13", "--04-13", "2015-04-13T-:30",
    "2015-04-13T13:-:17", "-----T07:15", "2015-02--", "2015-04-13T-",
    "2022-07--T-", "2015-04-13T10", "2015-04-13T10:30:15.250"
  )
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(
      fields(x, parse_cdisc_datetime),
      rbind(
        c(2015, NA, NA, NA, NA, NA, 0),
        c(2015, 4, NA, NA, NA, NA, 0),
        c(2015, NA, 13, NA, NA, NA, 0),
        c(NA, 4, 13, NA, NA, NA, 0),
        c(2015, 4, 13, NA, 30, NA, 0),
        c(2015, 4, 13, 13, NA, 17, 0),
        c(NA, NA, NA, 7, 15, NA, 0),
        c(2015, 2, NA, NA, NA, NA, 0),
        c(2015, 4, 13, NA, NA, NA, 0),
        c(2022, 7, NA, NA, NA, NA, 0),
        c(2015, 4, 13, 10, NA, NA, 0),
        c(2015, 4, 13, 10, 30, 15.25, 0)
      )
    )
  })
})

test_that("valid partial ISO 8601 values are parsed as before", {
  x <- c(
    "2015", "2015-04", "2015-04-13", "20150413", "2015-04-13T10",
    "2015-04-13T10:30", "2015-04-13 10:30", "2015-04-13T10:30:15.250",
    "2015-04-13T10:30:15-04:00", " 2015-04-13"
  )
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(
      fields(x, parse_iso8601_datetime),
      rbind(
        c(2015, NA, NA, NA, NA, NA, 0),
        c(2015, 4, NA, NA, NA, NA, 0),
        c(2015, 4, 13, NA, NA, NA, 0),
        c(2015, 4, 13, NA, NA, NA, 0),
        c(2015, 4, 13, 10, NA, NA, 0),
        c(2015, 4, 13, 10, 30, NA, 0),
        c(2015, 4, 13, 10, 30, NA, 0),
        c(2015, 4, 13, 10, 30, 15.25, 0),
        c(2015, 4, 13, 10, 30, 15, -4),
        c(2015, 4, 13, NA, NA, NA, 0)
      )
    )
  })
})

test_that("a vector mixing real, impossible and missing values keeps its length", {
  x <- c("2015-02-28", NA, "2015-02-30", "2015", "2015-04-13T24:00", "", "2016-02-29")
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    for (parser in parsers) {
      expect_equal(
        refused(x, parser),
        c(FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE)
      )
      expect_equal(length(as.parttime(character(0), format = parser)), 0L)
    }
  })
})

test_that("a timespan is not built from an impossible value", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.timespan(c("2015-02-28", "2015-02-30", "2015-04-13T"), on.na = "suppress")
    expect_equal(unname(is.na(x)), c(FALSE, TRUE, TRUE))
    expect_equal(
      crayon::strip_style(format(x[1], quote = FALSE)),
      "[2015-02-28 — 2015-03-01)"
    )
  })
})
