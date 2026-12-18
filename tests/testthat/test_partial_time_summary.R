counts <- function(length, complete, partial, missing) {
  c(Length = length, Complete = complete, Partial = partial, "NA's" = missing)
}

test_that("summary() counts the complete, partial and missing values", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c(
    "2019", "2019-03-04T10:30:15", NA, "2019-03-04T10:30+05:30",
    "2019-03-04T10:30:15.5-04:00", "2019-03-04"
  ))
  expect_identical(summary(x), counts(6L, 2L, 3L, 1L))
  # the three kinds are every value
  expect_identical(sum(summary(x)[-1]), length(x))
})

test_that("summary() counts a value with a field missing before a known one as partial", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- suppressWarnings(as.parttime(
    c("2003---15", "--12-15T13:15:17", "2003-12-15T13:15:17"),
    format = parse_cdisc_datetime
  ))
  expect_identical(summary(x), counts(3L, 1L, 2L, 0L))
})

test_that("summary() counts a full date and time with no UTC offset as partial", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c("2019-03-04T10:30:15", "2019-03-04T10:30:15Z", "2019-03-04T10:30:15+05:30"))
  expect_identical(summary(x), counts(3L, 2L, 1L, 0L))
})

test_that("summary() of no values, one value and missing values", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(summary(as.parttime(character(0))), counts(0L, 0L, 0L, 0L))
  expect_identical(summary(as.parttime("2019-03-04T10:30:15")), counts(1L, 1L, 0L, 0L))
  expect_identical(summary(as.parttime("2019")), counts(1L, 0L, 1L, 0L))
  expect_identical(summary(as.parttime(NA_character_)), counts(1L, 0L, 0L, 1L))
  # missing whether or not it holds the assumed offset
  expect_identical(summary(c(parttime(NA), as.parttime(NA_character_))), counts(2L, 0L, 0L, 2L))
})

test_that("summary() of a data frame shows the counts of a partial time column", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2019", "2019-03-04T10:30:15", NA, "2019-03-04T10:30+05:30"))
  shown <- summary(data.frame(id = 1:4, t = x))
  expect_s3_class(shown, "table")
  expect_identical(dim(shown), c(6L, 2L))
  expect_identical(
    unname(shown[, 2]),
    c("Length  :4  ", "Complete:1  ", "Partial :2  ", "NA's    :1  ", NA, NA)
  )
  # the other column is summarised as it is without the partial times
  expect_identical(unname(shown[, 1]), unname(summary(data.frame(id = 1:4))[, 1]))

  # and alone in the data frame
  shown <- summary(data.frame(t = x))
  expect_identical(
    unname(shown[, 1]),
    c("Length  :4  ", "Complete:1  ", "Partial :2  ", "NA's    :1  ")
  )
})
