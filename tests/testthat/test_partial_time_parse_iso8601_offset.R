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
