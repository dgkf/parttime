plain_lines <- function(x) crayon::strip_style(utils::capture.output(print(x)))

test_that("a data.frame with a partial_time column formats and prints", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    df <- data.frame(a = 1:3)
    df$x <- as.parttime(c("2015-04-13T10:30", NA, "2015-04-13T10:30+02:00"))

    expect_equal(
      crayon::strip_style(unclass(format(df)$x)),
      c("\"2015-04-13 10:30\"", "NA", "\"2015-04-13 10:30+02:00\"")
    )
    expect_equal(
      plain_lines(df),
      c("  a                        x",
        "1 1       \"2015-04-13 10:30\"",
        "2 2                       NA",
        "3 3 \"2015-04-13 10:30+02:00\"")
    )
  })
})

test_that("a data.frame with a partial_time column and no rows prints", {
  df <- data.frame(a = integer(0))
  df$x <- as.parttime(character(0))
  expect_equal(unclass(format(df)$x), character(0))
  expect_equal(plain_lines(df), c("[1] a x", "<0 rows> (or 0-length row.names)"))
})

test_that("a data.frame with a partial_time column of only NA prints", {
  df <- data.frame(a = 1L)
  df$x <- as.parttime(NA_character_)
  expect_equal(plain_lines(df), c("  a  x", "1 1 NA"))
})

test_that("format() of a partial_time ignores the arguments format() takes for other types", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2015-04-13T10:30+02:00", NA))
    expect_equal(
      format(x, justify = "left", digits = 3, na.encode = FALSE, width = 40),
      format(x)
    )
    # the arguments of its own are still used
    expect_equal(
      crayon::strip_style(format(x, tz = FALSE)),
      c("\"2015-04-13 10:30\"", "NA")
    )
    expect_equal(
      crayon::strip_style(format(x[1], verbose = TRUE)),
      "\"2015-04-13 10:30:??+02:00\""
    )
  })
})

test_that("a data.frame with a timespan column formats and prints", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    df <- data.frame(a = 1:2)
    df$x <- as.timespan(as.parttime(c("2015-04-13T10:30", NA)))
    expect_equal(
      crayon::strip_style(unclass(format(df)$x)),
      c("[2015-04-13 10:30 \u2014 2015-04-13 10:31)", "NA")
    )
    expect_equal(
      plain_lines(df)[2],
      "1 1 [2015-04-13 10:30 \u2014 2015-04-13 10:31)"
    )
  })
})
