# Extracted from test_partial_time_pillar.R:61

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
expect_silent(shaft <- pillar::pillar_shaft(as.parttime(character(0))))
expect_equal(attr(shaft, "width"), 0L)
expect_s3_class(shaft, "pillar_shaft_partial_time")
ts <- as.timespan(as.parttime(character(0)))
expect_silent(shaft <- pillar::pillar_shaft(ts))
expect_equal(attr(shaft, "width"), 0L)
