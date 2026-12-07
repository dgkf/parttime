offset_hours <- function(x) {
  expect_silent(out <- as.parttime(x))
  unname(as.matrix(out))[, 7]
}

test_that("a lowercase z is UTC, whatever offset is assumed", {
  x <- c(
    "2011-06-13T08:35:32z", "2011-06-13T08:35:32Z", "2011-06-13T08:35z",
    "2011-06-13T08z", "20110613T083532z", "2011-06-13T08:35:32.123z",
    "2011-06-13T08:35:32,5z"
  )
  # an assumed offset of five hours, and none, show that the text was read
  for (assumed in list(300, NA, 0)) {
    withr::with_options(list(parttime.assume_tz_offset = assumed), {
      expect_identical(offset_hours(x), rep(0, length(x)))
      expect_identical(offset_hours("2011-06-13T08:35:32z"), 0)
      expect_identical(
        offset_hours(c("2011-06-13T08:35:32", "2011-06-13T08:35:32z")),
        c(assumed / 60, 0)
      )
    })
  }
})

test_that("a value with a lowercase z equals the one with an uppercase Z", {
  withr::local_options(parttime.assume_tz_offset = NA)
  expect_identical(
    unname(as.matrix(as.parttime("2011-06-13T08:35:32z"))),
    unname(as.matrix(as.parttime("2011-06-13T08:35:32Z")))
  )
})

test_that("each written offset is read with its sign, hours and minutes", {
  withr::local_options(parttime.assume_tz_offset = NA)
  cases <- rbind(
    data.frame(text = "2011-06-13T08:35:32Z", tzhour = 0),
    data.frame(text = "2011-06-13T08:35:32z", tzhour = 0),
    data.frame(text = "2011-06-13T08:35:32+00:00", tzhour = 0),
    data.frame(text = "2011-06-13T08:35:32+05", tzhour = 5),
    data.frame(text = "2011-06-13T08:35:32-05", tzhour = -5),
    data.frame(text = "2011-06-13T08:35:32+05:30", tzhour = 5.5),
    data.frame(text = "2011-06-13T08:35:32-05:30", tzhour = -5.5),
    data.frame(text = "2011-06-13T08:35:32-00:30", tzhour = -0.5),
    data.frame(text = "2011-06-13T08:35:32+00:20", tzhour = 20 / 60),
    data.frame(text = "2011-06-13T08:35:32+12:45", tzhour = 12.75),
    data.frame(text = "20110613T083532+0530", tzhour = 5.5),
    data.frame(text = "20110613T083532-0930", tzhour = -9.5),
    data.frame(text = "2011-06-13T08:35:32", tzhour = NA),
    data.frame(text = "2011-06-13", tzhour = NA)
  )
  expect_identical(offset_hours(cases$text), cases$tzhour)
  expect_identical(offset_hours(NA_character_), NA_real_)
  expect_identical(length(as.parttime(character(0))), 0L)
})

# Times of each precision, in the form with separators and the form without.
offset_times <- rbind(
  data.frame(extended = "T10", basic = "T10", hour = 10, min = NA, sec = NA),
  data.frame(extended = "T10.5", basic = "T10.5", hour = 10, min = 30, sec = 0),
  data.frame(extended = "T10,25", basic = "T10,25", hour = 10, min = 15, sec = 0),
  data.frame(extended = "T10:30", basic = "T1030", hour = 10, min = 30, sec = NA),
  data.frame(extended = "T10:30.5", basic = "T1030.5", hour = 10, min = 30, sec = 30),
  data.frame(extended = "T10:30:15", basic = "T103015", hour = 10, min = 30, sec = 15),
  data.frame(extended = "T10:30:15.25", basic = "T103015.25", hour = 10, min = 30, sec = 15.25)
)

# Offsets in both forms; hours alone and `Z` are written the same in each.
offset_forms <- rbind(
  data.frame(extended = "", basic = "", tzhour = NA),
  data.frame(extended = "Z", basic = "Z", tzhour = 0),
  data.frame(extended = "z", basic = "z", tzhour = 0),
  data.frame(extended = "+05", basic = "+05", tzhour = 5),
  data.frame(extended = "-05", basic = "-05", tzhour = -5),
  data.frame(extended = "+05:30", basic = "+0530", tzhour = 5.5),
  data.frame(extended = "-05:30", basic = "-0530", tzhour = -5.5),
  data.frame(extended = "-00:30", basic = "-0030", tzhour = -0.5),
  data.frame(extended = "+00:00", basic = "+0000", tzhour = 0),
  data.frame(extended = "+14:00", basic = "+1400", tzhour = 14)
)

test_that("an offset is read after a time of every precision", {
  # no offset is assumed, so that the seventh field is the one written
  withr::local_options(parttime.assume_tz_offset = NA)
  for (i in seq_len(nrow(offset_times))) {
    time <- offset_times[i, ]
    expected <- cbind(
      2015, 4, 13, time$hour, time$min, time$sec, offset_forms$tzhour
    )
    extended <- paste0("2015-04-13", time$extended, offset_forms$extended)
    expect_silent(x <- as.parttime(extended))
    expect_identical(unname(as.matrix(x)), expected)

    basic <- paste0("20150413", time$basic, offset_forms$basic)
    expect_silent(x <- as.parttime(basic))
    expect_identical(unname(as.matrix(x)), expected)
  }
})

test_that("an offset with minutes is read after an hour alone", {
  withr::local_options(parttime.assume_tz_offset = NA)
  expect_silent(x <- as.parttime(c(
    "2015-04-13T10+05:30", "2015-04-13T10.5+05:30", "2015-04-13T10,5-00:30",
    "20150413T10+0530", "2015-04-13 10+05:30", "2015-103T10-05:30",
    "2015-W16-1T10+05:45"
  )))
  expect_identical(
    unname(as.matrix(x)),
    rbind(
      c(2015, 4, 13, 10, NA, NA, 5.5),
      c(2015, 4, 13, 10, 30, 0, 5.5),
      c(2015, 4, 13, 10, 30, 0, -0.5),
      c(2015, 4, 13, 10, NA, NA, 5.5),
      c(2015, 4, 13, 10, NA, NA, 5.5),
      c(2015, 4, 13, 10, NA, NA, -5.5),
      c(2015, 4, 13, 10, NA, NA, 5.75)
    )
  )
  expect_identical(
    unname(as.matrix(as.parttime("2015-04-13T10+05:30"))),
    rbind(c(2015, 4, 13, 10, NA, NA, 5.5))
  )
})

test_that("an offset in the other form than its time is not parsed", {
  with_minutes <- offset_forms$tzhour %in% c(5.5, -5.5, -0.5, 14) |
    offset_forms$extended == "+00:00"
  for (i in seq_len(nrow(offset_times))) {
    time <- offset_times[i, ]
    x <- c(
      paste0("2015-04-13", time$extended, offset_forms$basic[with_minutes]),
      paste0("20150413", time$basic, offset_forms$extended[with_minutes])
    )
    expect_identical(
      unname(is.na(suppressWarnings(as.parttime(x)))),
      rep(TRUE, length(x))
    )
  }
})

test_that("an offset after an hour alone has two digits of minutes or none", {
  x <- c(
    "2015-04-13T10+05:3", "2015-04-13T10+05:", "2015-04-13T10+05:300",
    "2015-04-13T10+05:60", "20150413T10+053", "2015-04-13T10+5:30",
    "2015-04-13T10+15:00", "2015-04-13T10-12:30"
  )
  expect_identical(
    unname(is.na(suppressWarnings(as.parttime(x)))),
    rep(TRUE, length(x))
  )
})
