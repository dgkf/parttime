withr::local_options(
  list(parttime.assume_tz_offset = 0, width = 100),
  .local_envir = teardown_env()
)

pttm_text <- c("2019", "2020-03-04T10:00+05:30", NA)

# a pillar shaft as plain values: its class, width, and the formatted cells
shaft_parts <- function(shaft) {
  cells <- format(shaft, width = attr(shaft, "width"))
  list(
    class = class(shaft),
    width = attr(shaft, "width"),
    cells = crayon::strip_style(as.character(cells)),
    align = attr(cells, "align")
  )
}

test_that("a partial_time builds a pillar shaft that formats to its values", {
  cases <- list(
    several = list(
      x = as.parttime(pttm_text),
      width = 22L,
      cells = c("2019", "2020-03-04 10:00+05:30", "NA")
    ),
    one = list(x = as.parttime("2019-03"), width = 7L, cells = "2019-03"),
    missing = list(x = as.parttime(NA), width = 2L, cells = "NA"),
    empty = list(x = as.parttime(character(0)), width = 0L, cells = character(0))
  )
  for (nm in names(cases)) {
    case <- cases[[nm]]
    expect_identical(
      shaft_parts(pillar::pillar_shaft(case$x)),
      list(
        class = c("pillar_shaft_partial_time", "pillar_shaft"),
        width = case$width,
        cells = case$cells,
        align = "left"
      ),
      info = nm
    )
  }
})

test_that("a timespan builds a pillar shaft that formats to its values", {
  cases <- list(
    several = list(
      x = as.timespan(as.parttime(pttm_text)),
      width = 49L,
      cells = c(
        "[2019 \u2014 2020)",
        "[2020-03-04 10:00+05:30 \u2014 2020-03-04 10:01+05:30)",
        "NA"
      )
    ),
    one = list(
      x = as.timespan(as.parttime("2019-03")),
      width = 19L,
      cells = "[2019-03 \u2014 2019-04)"
    ),
    missing = list(x = as.timespan(as.parttime(NA)), width = 2L, cells = "NA"),
    empty = list(
      x = as.timespan(as.parttime(character(0))),
      width = 0L,
      cells = character(0)
    )
  )
  for (nm in names(cases)) {
    case <- cases[[nm]]
    expect_identical(
      shaft_parts(pillar::pillar_shaft(case$x)),
      list(
        class = c("pillar_shaft_timespan", "pillar_shaft"),
        width = case$width,
        cells = case$cells,
        align = "left"
      ),
      info = nm
    )
  }
})

test_that("the column type of each class is abbreviated in a tibble header", {
  expect_identical(pillar::type_sum(as.parttime(pttm_text)), "pttm")
  expect_identical(pillar::type_sum(as.timespan(as.parttime(pttm_text))), "tmspn")
})

test_that("a tibble with a partial_time column formats and prints its values", {
  skip_if_not_installed("tibble")
  tbl <- tibble::tibble(x = as.parttime(pttm_text))
  expected <- c(
    "  x                     ",
    "  <pttm>                ",
    "1 2019                  ",
    "2 2020-03-04 10:00+05:30",
    "3 NA                    "
  )
  # the first line counts rows and columns with a sign that depends on the
  # locale, so it is left out
  expect_identical(crayon::strip_style(format(tbl))[-1], expected)
  expect_identical(crayon::strip_style(capture.output(print(tbl)))[-1], expected)
})

test_that("a tibble with a timespan column formats and prints its values", {
  skip_if_not_installed("tibble")
  tbl <- tibble::tibble(x = as.timespan(as.parttime(pttm_text)))
  expected <- c(
    "  x                                                ",
    "  <tmspn>                                          ",
    "1 [2019 \u2014 2020)                                    ",
    "2 [2020-03-04 10:00+05:30 \u2014 2020-03-04 10:01+05:30)",
    "3 NA                                               "
  )
  expect_identical(crayon::strip_style(format(tbl))[-1], expected)
  expect_identical(crayon::strip_style(capture.output(print(tbl)))[-1], expected)
})

test_that("a tibble with no rows prints the type of each column", {
  skip_if_not_installed("tibble")
  x <- as.parttime(character(0))
  printed <- crayon::strip_style(format(tibble::tibble(x = x, y = as.timespan(x))))
  expect_length(printed, 2)
  expect_match(printed[2], "2 variables: x <pttm>, y <tmspn>", fixed = TRUE)
})
