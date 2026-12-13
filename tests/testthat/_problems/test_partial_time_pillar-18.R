# Extracted from test_partial_time_pillar.R:18

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "parttime", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
skip_if_not_installed("dplyr")
tibble_lines <- function(x) {
  crayon::strip_style(utils::capture.output(print(x, width = 80)))
}

# test -------------------------------------------------------------------------
withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2015-04-13T10:30", NA, "2015-04-13T10:30+02:00"))
    expect_equal(
      tibble_lines(dplyr::tibble(x = x)),
      c("# A tibble: 3 × 1",
        "  x                     ",
        "  <pttm>                ",
        "1 2015-04-13 10:30      ",
        "2 NA                    ",
        "3 2015-04-13 10:30+02:00")
    )
  })
