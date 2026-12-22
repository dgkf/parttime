test_that("a partial time vector gives a pillar shaft of its formatted values", {
  x <- as.parttime(c("2020-01", NA, "2020-05-06 07:08:09"))
  shaft <- pillar::pillar_shaft(x)

  expect_s3_class(
    shaft,
    c("pillar_shaft_partial_time", "pillar_shaft"),
    exact = TRUE
  )
  expect_equal(attr(shaft, "width"), 19L)

  ornament <- format(shaft, width = 19L)
  expect_equal(
    crayon::strip_style(as.character(ornament)),
    c("2020-01", "NA", "2020-05-06 07:08:09")
  )
  expect_equal(attr(ornament, "align"), "left")
})

test_that("a partial time column prints in a pillar", {
  x <- as.parttime(c("2020-01", NA, "2020-05-06 07:08:09"))

  expect_equal(
    crayon::strip_style(format(pillar::pillar(x, "x"))),
    c(
      "x                  ",
      "<pttm>             ",
      "2020-01            ",
      "NA                 ",
      "2020-05-06 07:08:09"
    )
  )
})

test_that("a timespan vector gives a pillar shaft of its formatted values", {
  x <- as.timespan(as.parttime(c("2020-01", NA)))
  shaft <- pillar::pillar_shaft(x)

  expect_s3_class(
    shaft,
    c("pillar_shaft_timespan", "pillar_shaft"),
    exact = TRUE
  )
  expect_equal(attr(shaft, "width"), 19L)

  ornament <- format(shaft, width = 19L)
  expect_equal(
    crayon::strip_style(as.character(ornament)),
    c("[2020-01 \u2014 2020-02)", "NA")
  )
  expect_equal(attr(ornament, "align"), "left")
})

test_that("a timespan column prints in a pillar", {
  x <- as.timespan(as.parttime(c("2020-01", NA)))

  expect_equal(
    crayon::strip_style(format(pillar::pillar(x, "x"))),
    c(
      "x                  ",
      "<tmspn>            ",
      "[2020-01 \u2014 2020-02)",
      "NA                 "
    )
  )
})
