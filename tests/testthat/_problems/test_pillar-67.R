# Extracted from test_pillar.R:67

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
cases <- list(
    several = list(
      x = as.timespan(as.parttime(pttm_text)),
      width = 49L,
      cells = c(
        "[2019 — 2020)",
        "[2020-03-04 10:00+05:30 — 2020-03-04 10:01+05:30)",
        "NA"
      )
    ),
    one = list(
      x = as.timespan(as.parttime("2019-03")),
      width = 19L,
      cells = "[2019-03 — 2019-04)"
    ),
    missing = list(x = as.timespan(as.parttime(NA)), width = 2L, cells = "NA"),
    empty = list(
      x = as.timespan(as.parttime(character(0))),
      width = 0L,
      cells = character(0)
    )
  )
