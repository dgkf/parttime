# Extracted from test_partial_time_pillar.R:39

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
    x <- as.timespan(as.parttime(c("2015-04-13T10:30", NA)))
    expect_equal(
      tibble_lines(dplyr::tibble(x = x)),
      c("# A tibble: 2 × 1",
        "  x                                      ",
        "  <tmspn>                                ",
        "1 [2015-04-13 10:30 — 2015-04-13 10:31)",
        "2 NA                                     ")
    )
  })
