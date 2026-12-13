# Extracted from test_partial_time_pillar.R:26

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
expect_equal(
    tibble_lines(dplyr::tibble(x = as.parttime(NA_character_))),
    c("# A tibble: 1 × 1", "  x     ", "  <pttm>", "1 NA    ")
  )
