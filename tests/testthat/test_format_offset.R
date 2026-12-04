withr::local_options(parttime.assume_tz_offset = 0, .local_envir = teardown_env())

plain <- function(x, ...) crayon::strip_style(format(x, ..., quote = FALSE))

test_that("format() writes an offset with one sign and its own hour and minute", {
  cases <- c(
    "2024-03-10T08:00-04:00" = "2024-03-10 08:00-04:00",
    "2024-03-10T08:00-05:30" = "2024-03-10 08:00-05:30",
    "2024-03-10T08:00-03:30" = "2024-03-10 08:00-03:30",
    "2024-03-10T08:00-00:30" = "2024-03-10 08:00-00:30",
    "2024-03-10T08:00-12:00" = "2024-03-10 08:00-12:00",
    "2024-03-10T08:00+05:30" = "2024-03-10 08:00+05:30",
    "2024-03-10T08:00+05:45" = "2024-03-10 08:00+05:45",  # Nepal
    "2024-03-10T08:00+14:00" = "2024-03-10 08:00+14:00",
    # twenty minutes is not an exact fraction of an hour in binary
    "2024-03-10T08:00+05:20" = "2024-03-10 08:00+05:20",
    "2024-03-10T08:00-05:20" = "2024-03-10 08:00-05:20",
    "2024-03-10T08:00:15.250-09:30" = "2024-03-10 08:00:15.250-09:30"
  )
  expect_equal(plain(as.parttime(names(cases))), unname(cases))
  # one at a time, so that no value owes its text to its neighbours
  for (i in seq_along(cases)) {
    expect_equal(plain(as.parttime(names(cases)[i])), cases[[i]])
  }
})

test_that("format() writes a zero offset as +00:00 when asked for it", {
  x <- as.parttime(c("2024-03-10T08:00+00:00", "2024-03-10T08:00Z", "2024-03-10T08:00"))
  expect_equal(plain(x, tz = TRUE), rep("2024-03-10 08:00+00:00", 3))
  # an offset equal to the assumed one is still left out by default
  expect_equal(plain(x), rep("2024-03-10 08:00", 3))
})

test_that("format() handles a vector mixing offsets and missing values", {
  x <- as.parttime(c(
    "2024-03-10T08:00-04:00", NA, "2024-03-10T08:00+05:45", "2024-03-10T08:00",
    "2024-03-10T08:00-05:30", "2024"
  ))
  expect_equal(
    plain(x),
    c("2024-03-10 08:00-04:00", "NA", "2024-03-10 08:00+05:45",
      "2024-03-10 08:00", "2024-03-10 08:00-05:30", "2024")
  )
  expect_equal(
    plain(x, tz = FALSE),
    c("2024-03-10 08:00", "NA", "2024-03-10 08:00", "2024-03-10 08:00",
      "2024-03-10 08:00", "2024")
  )
  expect_equal(format(as.parttime(character(0))), character(0))
})

test_that("format() leaves out a negative assumed offset and a missing one", {
  withr::local_options(parttime.assume_tz_offset = -240)
  x <- as.parttime(c("2024-03-10T08:00", "2024-03-10T08:00-04:00", "2024-03-10T08:00+02:00"))
  expect_equal(
    plain(x),
    c("2024-03-10 08:00", "2024-03-10 08:00", "2024-03-10 08:00+02:00")
  )
  expect_equal(
    plain(x, tz = TRUE),
    c("2024-03-10 08:00-04:00", "2024-03-10 08:00-04:00", "2024-03-10 08:00+02:00")
  )

  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c("2024-03-10T08:00", "2024-03-10T08:00-04:00", "2024-03-10T08:00Z"))
  expect_equal(
    plain(x),
    c("2024-03-10 08:00", "2024-03-10 08:00-04:00", "2024-03-10 08:00+00:00")
  )
})

test_that("print() and a timespan show the same offset text", {
  x <- as.parttime(c("2024-03-10T08:00-04:00", "2024-03-10T08:00-05:30", "2024-03-10T08:00+05:45"))
  printed <- crayon::strip_style(capture.output(print(x)))
  expect_true(any(grepl("\"2024-03-10 08:00-04:00\"", printed, fixed = TRUE)))
  expect_true(any(grepl("\"2024-03-10 08:00-05:30\"", printed, fixed = TRUE)))
  expect_false(any(grepl("+-", printed, fixed = TRUE)))

  expect_equal(
    plain(as.timespan(x)),
    c("[2024-03-10 08:00-04:00 — 2024-03-10 08:01-04:00)",
      "[2024-03-10 08:00-05:30 — 2024-03-10 08:01-05:30)",
      "[2024-03-10 08:00+05:45 — 2024-03-10 08:01+05:45)")
  )
})

test_that("format() output with a negative offset reads back as the same value", {
  x <- as.parttime(c("2024-03-10T08:00:00-04:00", "2024-03-10T08:00:00-05:30"))
  back <- as.parttime(plain(x))
  expect_equal(unname(as.matrix(back)), unname(as.matrix(x)))
  expect_equal(unname(back[, "tzhour"]), c(-4, -5.5))
})

test_that("as.character() writes an offset with one sign and its own hour and minute", {
  cases <- c(
    "2024-03-10T08:00:00-04:00" = "2024-03-10 08:00:00.000 -0400",
    "2024-03-10T08:00:00-05:30" = "2024-03-10 08:00:00.000 -0530",
    "2024-03-10T08:00:00-03:30" = "2024-03-10 08:00:00.000 -0330",
    "2024-03-10T08:00:00-00:30" = "2024-03-10 08:00:00.000 -0030",
    "2024-03-10T08:00:00+05:30" = "2024-03-10 08:00:00.000 +0530",
    "2024-03-10T08:00:00+05:45" = "2024-03-10 08:00:00.000 +0545",
    "2024-03-10T08:00:00+05:20" = "2024-03-10 08:00:00.000 +0520",
    "2024-03-10T08:00:00Z"      = "2024-03-10 08:00:00.000 +0000",
    "2024-03-10T08:00:15.250-09:30" = "2024-03-10 08:00:15.250 -0930",
    "2024-03-10"                = "2024-03-10 +0000"
  )
  expect_equal(as.character(as.parttime(names(cases))), unname(cases))
  for (i in seq_along(cases)) {
    expect_equal(as.character(as.parttime(names(cases)[i])), cases[[i]])
  }
})

test_that("as.character() handles missing values, a missing offset and length 0", {
  x <- as.parttime(c("2024-03-10T08:00:00-04:00", NA, "2024-03-10T08:00:00+05:45"))
  expect_equal(
    as.character(x),
    c("2024-03-10 08:00:00.000 -0400", NA, "2024-03-10 08:00:00.000 +0545")
  )
  expect_equal(as.character(as.parttime(character(0))), character(0))

  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c("2024-03-10T08:00:00", "2024-03-10T08:00:00-04:00"))
  expect_equal(
    as.character(x),
    c("2024-03-10 08:00:00.000", "2024-03-10 08:00:00.000 -0400")
  )
})
