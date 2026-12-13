skip_if_not_installed("dplyr")

tibble_lines <- function(x) {
  crayon::strip_style(utils::capture.output(print(x, width = 80)))
}

test_that("a tibble with a partial_time column prints", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2015-04-13T10:30", NA, "2015-04-13T10:30+02:00"))
    expect_equal(
      tibble_lines(dplyr::tibble(x = x)),
      c("# A tibble: 3 \u00d7 1",
        "  x                     ",
        "  <pttm>                ",
        "1 2015-04-13 10:30      ",
        "2 NA                    ",
        "3 2015-04-13 10:30+02:00")
    )
  })
})

test_that("a tibble with a partial_time column of only NA prints", {
  expect_equal(
    tibble_lines(dplyr::tibble(x = as.parttime(NA_character_))),
    c("# A tibble: 1 \u00d7 1", "  x     ", "  <pttm>", "1 NA    ")
  )
})

test_that("a tibble with a timespan column prints", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.timespan(as.parttime(c("2015-04-13T10:30", NA)))
    expect_equal(
      tibble_lines(dplyr::tibble(x = x)),
      c("# A tibble: 2 \u00d7 1",
        "  x                                    ",
        "  <tmspn>                              ",
        "1 [2015-04-13 10:30 \u2014 2015-04-13 10:31)",
        "2 NA                                   ")
    )
  })
})

test_that("a tibble with no rows prints", {
  expect_equal(
    tibble_lines(dplyr::tibble(x = as.parttime(character(0)))),
    c("# A tibble: 0 \u00d7 1", "# \u2139 1 variable: x <pttm>")
  )
  expect_equal(
    tibble_lines(dplyr::tibble(x = as.timespan(as.parttime(character(0))))),
    c("# A tibble: 0 \u00d7 1", "# \u2139 1 variable: x <tmspn>")
  )
})

test_that("a pillar of no values is zero wide", {
  x <- as.parttime(character(0))
  expect_silent(shaft <- pillar::pillar_shaft(x))
  expect_s3_class(shaft, "pillar_shaft_partial_time")
  expect_equal(attr(shaft, "width"), 0L)
  expect_silent(pillar::pillar(x))

  ts <- as.timespan(x)
  expect_silent(shaft <- pillar::pillar_shaft(ts))
  expect_s3_class(shaft, "pillar_shaft_timespan")
  expect_equal(attr(shaft, "width"), 0L)
  expect_silent(pillar::pillar(ts))
})
