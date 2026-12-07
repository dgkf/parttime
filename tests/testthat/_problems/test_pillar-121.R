# Extracted from test_pillar.R:121

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "parttime", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
withr::local_options(
  list(parttime.assume_tz_offset = 0, width = 100),
  .local_envir = teardown_env()
)
pttm_text <- c("2019", "2020-03-04T10:00+05:30", NA)
shaft_parts <- function(shaft) {
  cells <- format(shaft, width = attr(shaft, "width"))
  list(
    class = class(shaft),
    width = attr(shaft, "width"),
    cells = crayon::strip_style(as.character(cells)),
    align = attr(cells, "align")
  )
}

# test -------------------------------------------------------------------------
skip_if_not_installed("tibble")
x <- as.parttime(character(0))
printed <- crayon::strip_style(format(tibble::tibble(x = x, y = as.timespan(x))))
