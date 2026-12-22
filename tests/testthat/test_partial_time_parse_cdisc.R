test_that("parsing cdisc dates works for example date strings", {
  pttms <- expect_silent(as.parttime(cdisc_datetimes_decreasing_sensitivity, format = parse_cdisc_datetime))
  pttm_mat <- expect_silent(as.matrix(pttms))

  expect_true(all(pttm_mat[, "year"] == 2003))

  expect_true(all(pttm_mat[1:6, "month"] == 12))
  expect_true(all(is.na(pttm_mat[7, "month"])))

  expect_true(all(pttm_mat[1:5, "day"] == 15))
  expect_true(all(is.na(pttm_mat[6:7, "day"])))

  expect_true(all(pttm_mat[1:4, "hour"] == 13))
  expect_true(all(is.na(pttm_mat[5:7, "hour"])))

  expect_true(all(pttm_mat[1:3, "min"] == 14))
  expect_true(all(is.na(pttm_mat[4:7, "min"])))

  expect_true(all(pttm_mat[1, "sec"] == 17.123))
  expect_true(all(pttm_mat[2, "sec"] == 17))
  expect_true(all(is.na(pttm_mat[3:7, "sec"])))
})

test_that("parsing cdisc dates requires dash separator", {
  no_seps <- c("20220101", "20220101T01:02", "20220101T0102", "2022-01-01T0102")
  pttms <- expect_warning(as.parttime(no_seps, format = parse_cdisc_datetime))
  expect_true(all(is.na(pttms)))
})

test_that("parsing cdisc dates disallows comma fraction separators", {
  comma_seps <- c("2022-01-01T01:01:01,0")
  pttms <- expect_warning(as.parttime(comma_seps, format = parse_cdisc_datetime))
  expect_true(all(is.na(pttms)))
})

test_that("parsing cdisc missing-in-the-middle is silent", {
  pttms <- expect_silent(
    as.parttime(cdisc_missing_in_middle, format = parse_cdisc_datetime)
  )
})

test_that("parsing cdisc missing-in-the-middle preserves proper NAs", {
  pttms <- expect_silent(as.parttime(cdisc_missing_in_middle, format = parse_cdisc_datetime))
  pttm_mat <- expect_silent(as.matrix(pttms))

  expect_true(all(pttm_mat[c(1:4, 8:12), "year"] == 2003))
  expect_true(all(is.na(pttm_mat[-c(1:4, 8:12), "year"])))

  expect_true(all(pttm_mat[c(1:3, 5, 7, 9:12, 14:17), "month"] == 12))
  expect_true(all(is.na(pttm_mat[-c(1:3, 5, 7, 9:12, 14:17), "month"])))

  expect_true(all(pttm_mat[c(1:5, 7:8, 10:13, 15:17), "day"] == 15))
  expect_true(all(is.na(pttm_mat[-c(1:5, 7:8, 10:13, 15:17), "day"])))

  expect_true(all(pttm_mat[c(1, 3, 7:9, 11:14, 16:17), "hour"] == 13))
  expect_true(all(is.na(pttm_mat[-c(1, 3, 6:9, 11:14, 16:17), "hour"])))

  expect_true(all(pttm_mat[c(1:2, 6:10, 12:15, 17), "min"] == 15))
  expect_true(all(is.na(pttm_mat[-c(1:2, 6:10, 12:15, 17), "min"])))

  expect_true(all(pttm_mat[c(1, 3, 7:11, 13:16), "sec"] == 17))
  expect_true(all(is.na(pttm_mat[-c(1, 3, 7:11, 13:16), "sec"])))
})

# The seven fields of each value, as the CDISC parser reads them.
cdisc_fields <- function(x) {
  unname(as.matrix(suppressWarnings(as.parttime(x, format = parse_cdisc_datetime))))
}

test_that("an offset or Z after a time is read", {
  # SDTMIG: YYYY-MM-DDThh:mm:ss(.n+)?(((+|-)hh:mm)|Z)?
  cases <- rbind(
    data.frame(text = "2003-12-15T13:14:17Z", hour = 13, min = 14, sec = 17, tzhour = 0),
    data.frame(text = "2003-12-15T13:14:17+05:00", hour = 13, min = 14, sec = 17, tzhour = 5),
    data.frame(text = "2003-12-15T13:14:17-05:30", hour = 13, min = 14, sec = 17, tzhour = -5.5),
    data.frame(text = "2003-12-15T13:14:17+00:00", hour = 13, min = 14, sec = 17, tzhour = 0),
    data.frame(text = "2003-12-15T13:14:17-00:30", hour = 13, min = 14, sec = 17, tzhour = -0.5),
    data.frame(text = "2003-12-15T13:14:17+14:00", hour = 13, min = 14, sec = 17, tzhour = 14),
    data.frame(text = "2003-12-15T13:14:17-12:00", hour = 13, min = 14, sec = 17, tzhour = -12),
    data.frame(text = "2003-12-15T13:14:17.123Z", hour = 13, min = 14, sec = 17.123, tzhour = 0),
    data.frame(text = "2003-12-15T13:14:17.5-08:00", hour = 13, min = 14, sec = 17.5, tzhour = -8),
    data.frame(text = "2003-12-15T13:14Z", hour = 13, min = 14, sec = NA, tzhour = 0),
    data.frame(text = "2003-12-15T13:14+05:45", hour = 13, min = 14, sec = NA, tzhour = 5.75),
    data.frame(text = "2003-12-15T13Z", hour = 13, min = NA, sec = NA, tzhour = 0),
    data.frame(text = "2003-12-15T13-01:00", hour = 13, min = NA, sec = NA, tzhour = -1),
    data.frame(text = "2003-12-15T-:14+01:00", hour = NA, min = 14, sec = NA, tzhour = 1),
    data.frame(text = "2003-12-15T13:-:17Z", hour = 13, min = NA, sec = 17, tzhour = 0)
  )
  expected <- cbind(2003, 12, 15, cases$hour, cases$min, cases$sec, cases$tzhour)
  # the offset written is kept whatever offset is assumed
  for (assumed in list(300, NA, 0)) {
    withr::with_options(list(parttime.assume_tz_offset = assumed), {
      expect_identical(cdisc_fields(cases$text), expected)
      expect_identical(
        cdisc_fields("2003-12-15T13:14:17-05:30"),
        rbind(c(2003, 12, 15, 13, 14, 17, -5.5))
      )
      # a value with no offset written still takes the assumed one
      expect_identical(
        cdisc_fields(c("2003-12-15T13:14:17", "2003-12-15T13:14:17Z", NA))[, 7],
        c(assumed / 60, 0, NA)
      )
    })
  }
})

test_that("a complete value with an offset is silent, and equal under both parsers", {
  x <- c(
    "2003-12-15T13:14:17Z", "2003-12-15T13:14:17+05:00",
    "2003-12-15T13:14:17.123-05:30", "2003-12-15T13:14Z", "2003-12-15T13Z"
  )
  expect_silent(cdisc <- as.parttime(x, format = parse_cdisc_datetime))
  expect_silent(iso <- as.parttime(x))
  expect_identical(unname(as.matrix(cdisc)), unname(as.matrix(iso)))
})

test_that("an offset that is not in the SDTMIG form is not parsed", {
  x <- c(
    # no time for the offset to follow
    "2003-12-15Z", "2003-12-15+05:00", "2003-12Z", "2003Z",
    # lowercase, hours alone, no colon, one digit, a space before it
    "2003-12-15T13:14:17z", "2003-12-15T13:14:17+05", "2003-12-15T13:14:17+0500",
    "2003-12-15T13:14:17+5:00", "2003-12-15T13:14:17 +05:00",
    # a sign alone, minutes past 59, text after the offset
    "2003-12-15T13:14:17+", "2003-12-15T13:14:17+05:60", "2003-12-15T13:14:17ZZ",
    "2003-12-15T13:14:17+05:00Z"
  )
  expect_identical(
    unname(is.na(suppressWarnings(as.parttime(x, format = parse_cdisc_datetime)))),
    rep(TRUE, length(x))
  )
  expect_warning(
    as.parttime("2003-12-15T13:14:17+05", format = parse_cdisc_datetime),
    "could not be parsed"
  )
})

test_that("an offset outside -12:00 to +14:00 is not parsed", {
  expect_identical(
    unname(is.na(suppressWarnings(as.parttime(
      c(
        "2003-12-15T13:14:17+14:30", "2003-12-15T13:14:17+15:00",
        "2003-12-15T13:14:17-12:30", "2003-12-15T13:14:17-13:00",
        "2003-12-15T13:14:17+14:00", "2003-12-15T13:14:17-12:00"
      ),
      format = parse_cdisc_datetime
    )))),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE)
  )
})

test_that("an unknown component before a known one is parsed silently", {
  cases <- rbind(
    # unknown in the middle
    data.frame(text = "2003---15"),
    data.frame(text = "2003-12-15T-:15"),
    data.frame(text = "2003-12-15T13:-:17"),
    data.frame(text = "2003-12--T13:15:17"),
    data.frame(text = "2003----T13"),
    data.frame(text = "2003-12-15T-:-:17"),
    # unknown at the start
    data.frame(text = "--12-15"),
    data.frame(text = "----15"),
    data.frame(text = "-----T07:15"),
    data.frame(text = "--12-15T13:15:17"),
    data.frame(text = "--12"),
    # known to some precision and unknown after it
    data.frame(text = "2003"),
    data.frame(text = "2003-12"),
    data.frame(text = "2003-12-15"),
    data.frame(text = "2003-12-15T13"),
    data.frame(text = "2003-12-15T13:15"),
    data.frame(text = "2003-12-15T13:15:17"),
    data.frame(text = "2003-12-15T13:15:17.5"),
    data.frame(text = "2003-12--"),
    data.frame(text = "2003-12--T-"),
    data.frame(text = "2003-12-15T-"),
    data.frame(text = "2003-12-15T13:-"),
    # an offset after an unknown second is not a gap
    data.frame(text = "2003-12-15T13:15Z"),
    data.frame(text = "2003-12-15T13+05:00"),
    data.frame(text = "2003-12-15T13:15:17Z"),
    # nothing parsed
    data.frame(text = NA_character_),
    data.frame(text = ""),
    data.frame(text = "-"),
    data.frame(text = "2003-02-30"),
    data.frame(text = "--02-30")
  )
  for (assumed in list(0, NA, 300)) {
    withr::with_options(list(parttime.assume_tz_offset = assumed), {
      for (text in cases$text) {
        expect_silent(parse_cdisc_datetime(text))
        expect_silent(parse_cdisc_datetime(text, warn = TRUE))
      }
    })
  }
})

test_that("`warn` does not change what the CDISC parser gives", {
  x <- c("2003---15", "--12-15", "2003-12-15T-:15", "2003", NA)
  expect_identical(parse_cdisc_datetime(x, warn = FALSE), parse_cdisc_datetime(x))
  expect_silent(out <- as.parttime(x, format = parse_cdisc_datetime))
  expect_identical(unname(is.na(out)), c(rep(FALSE, 4), TRUE))
  # a value that is not parsed is still reported
  expect_warning(
    out <- as.parttime(c("2003---15", "2003-13"), format = parse_cdisc_datetime, warn = FALSE),
    "could not be parsed", class = "parttime_parse_failure"
  )
  expect_identical(unname(is.na(out)), c(FALSE, TRUE))
})

test_that("an offset after a time that is unknown throughout is not parsed", {
  cases <- rbind(
    data.frame(text = "2003-12-15T-Z", refused = TRUE),
    data.frame(text = "2003-12-15T-+05:00", refused = TRUE),
    data.frame(text = "2003-12-15T--05:00", refused = TRUE),
    data.frame(text = "2003-12-15T-:-Z", refused = TRUE),
    data.frame(text = "2003-12-15T-:-+05:00", refused = TRUE),
    data.frame(text = "2003-12-15T-:-:-Z", refused = TRUE),
    data.frame(text = "2003-12-15T-:-:--05:30", refused = TRUE),
    data.frame(text = "-----T-Z", refused = TRUE),
    # one known time component is enough
    data.frame(text = "2003-12-15T13Z", refused = FALSE),
    data.frame(text = "2003-12-15T-:14Z", refused = FALSE),
    data.frame(text = "2003-12-15T-:-:17Z", refused = FALSE),
    data.frame(text = "2003-12-15T-:-:17-05:30", refused = FALSE),
    data.frame(text = "-----T13+05:00", refused = FALSE),
    # an unknown time with no offset is the date alone
    data.frame(text = "2003-12-15T-", refused = FALSE),
    data.frame(text = "2003-12-15T-:-", refused = FALSE),
    data.frame(text = "2003-12-15T-:-:-", refused = FALSE)
  )
  # whatever offset is assumed, or none
  for (assumed in list(0, NA, 300)) {
    withr::with_options(list(parttime.assume_tz_offset = assumed), {
      expect_identical(
        unname(is.na(suppressWarnings(
          as.parttime(cases$text, format = parse_cdisc_datetime)
        ))),
        cases$refused
      )
      expect_true(all(is.na(suppressWarnings(
        parse_cdisc_datetime(cases$text[cases$refused])
      ))))
      expect_identical(
        cdisc_fields(c("2003-12-15T-:14Z", "2003-12-15T-:-:17-05:30", "2003-12-15T-")),
        rbind(
          c(2003, 12, 15, NA, 14, NA, 0),
          c(2003, 12, 15, NA, NA, 17, -5.5),
          c(2003, 12, 15, NA, NA, NA, assumed / 60)
        )
      )
    })
  }
})

test_that("an offset with no time to place is reported once, through `on.na`", {
  for (x in c("2003-12-15T-Z", "2003-12-15T-+05:00", "2003-12-15T-:-:-Z")) {
    reported <- capture_warnings(
      out <- as.parttime(x, format = parse_cdisc_datetime)
    )
    expect_identical(length(reported), 1L)
    expect_match(reported, "name no real date-time")
    expect_warning(as.parttime(x, format = parse_cdisc_datetime), class = "parttime_impossible_date")
    expect_true(is.na(out))

    expect_silent(m <- parse_cdisc_datetime(x))
    expect_true(all(is.na(m)))
    expect_silent(as.parttime(x, format = parse_cdisc_datetime, on.na = "suppress"))
    expect_error(
      as.parttime(x, format = parse_cdisc_datetime, on.na = "error"),
      "^Values name no real date-time",
      class = "parttime_impossible_date"
    )
  }
})

test_that("CDISC seconds that round to 60 stay within their minute", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # the text is 60 as a double
  expect_identical(as.numeric("59.99999999999999999"), 60)
  expect_silent(x <- as.parttime(
    c(
      "2015-04-13T10:30:59.99999999999999999",
      "2015-04-13T10:30:59.99999999999999999Z",
      "2015-04-13T10:30:59.9999999999", "2015-04-13T10:30:32.99999999999999999"
    ),
    format = parse_cdisc_datetime
  ))
  expect_identical(
    unname(as.matrix(x)),
    cbind(2015, 4, 13, 10, 30, c(60 - 1e-9, 60 - 1e-9, 59.9999999999, 33), 0)
  )
})
