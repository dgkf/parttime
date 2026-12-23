# A data frame column that is the vector `x`, whatever names it picked up.
expect_column <- function(column, x) {
  expect_true(is_partial_time(column))
  expect_identical(fields_of(column), fields_of(x))
}

pttm_values <- function() {
  as.parttime(c("2019", "2019-03-04T10:30:15", NA, "2019-03-04T10:30+05:30"))
}

test_that("data.frame() holds a partial time in one column", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- pttm_values()
  d <- data.frame(id = 1:4, t = x)
  expect_identical(names(d), c("id", "t"))
  expect_identical(nrow(d), length(x))
  expect_identical(dim(d), c(4L, 2L))
  expect_column(d$t, x)

  d <- data.frame(t = x)
  expect_identical(names(d), "t")
  expect_identical(nrow(d), length(x))
  expect_column(d$t, x)
})

test_that("as.data.frame() gives one column as long as the vector", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- pttm_values()
  d <- as.data.frame(x)
  expect_identical(dim(d), c(4L, 1L))
  expect_identical(names(d), "x")
  expect_column(d[[1]], x)
})

test_that("a data frame holds no, one and missing partial times", {
  withr::local_options(parttime.assume_tz_offset = 0)
  d <- data.frame(t = as.parttime(character(0)))
  expect_identical(dim(d), c(0L, 1L))
  expect_true(is_partial_time(d$t))

  d <- data.frame(t = as.parttime("2019-03-04"))
  expect_identical(dim(d), c(1L, 1L))
  expect_column(d$t, as.parttime("2019-03-04"))

  d <- data.frame(t = as.parttime(c(NA_character_, NA_character_)))
  expect_identical(dim(d), c(2L, 1L))
  expect_identical(is.na(d$t), c(TRUE, TRUE))
})

test_that("a partial time column can be assigned into a data frame", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- pttm_values()
  d <- data.frame(id = 1:4)
  d$t <- x
  expect_identical(names(d), c("id", "t"))
  expect_identical(nrow(d), 4L)
  expect_column(d$t, x)

  d <- data.frame(id = 1:4)
  d[["t"]] <- x
  expect_identical(names(d), c("id", "t"))
  expect_column(d$t, x)
})

test_that("cbind() of data frames keeps the column", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- pttm_values()
  d <- cbind(data.frame(id = 1:4), data.frame(t = x))
  expect_identical(names(d), c("id", "t"))
  expect_identical(nrow(d), 4L)
  expect_column(d$t, x)

  d <- cbind(data.frame(t = x), data.frame(u = x[4:1]))
  expect_identical(names(d), c("t", "u"))
  expect_column(d$t, x)
  expect_column(d$u, x[4:1])
})

test_that("merge() carries the column to the rows it belongs to", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- pttm_values()
  merged <- merge(
    data.frame(id = 1:4, t = x),
    data.frame(id = c(4L, 2L, 1L), value = c("d", "b", "a"))
  )
  expect_identical(names(merged), c("id", "t", "value"))
  expect_identical(merged$id, c(1L, 2L, 4L))
  expect_identical(merged$value, c("a", "b", "d"))
  expect_column(merged$t, x[c(1, 2, 4)])
})

test_that("rows of a data frame are taken with their partial times", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- pttm_values()
  d <- data.frame(id = 1:4, t = x)[c(4, 1), ]
  expect_identical(d$id, c(4L, 1L))
  expect_column(d$t, x[c(4, 1)])
})

test_that("write.csv() writes the column as text that reads back", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- pttm_values()
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(id = 1:4, t = x), path, row.names = FALSE)
  expect_identical(
    readLines(path),
    c("\"id\",\"t\"", "1,2019", "2,2019-03-04T10:30:15", "3,NA", "4,2019-03-04T10:30+05:30")
  )
  back <- utils::read.csv(path, colClasses = c("integer", "character"))
  expect_column(as.parttime(back$t), x)
})

test_that("a data frame with a partial time column prints one row for each value", {
  withr::local_options(parttime.assume_tz_offset = 0, crayon.enabled = FALSE)
  printed <- capture.output(print(data.frame(id = 1:4, t = pttm_values())))
  expect_length(printed, 5L)
  expect_match(printed[1], "^ +id +t$")
  expect_match(printed[2], "2019", fixed = TRUE)
  expect_match(printed[3], "2019-03-04 10:30:15", fixed = TRUE)
  expect_match(printed[4], "NA", fixed = TRUE)
  expect_match(printed[5], "2019-03-04 10:30+05:30", fixed = TRUE)
})

test_that("a data frame and a tibble hold the vector the same way", {
  skip_if_not_installed("tibble")
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- pttm_values()
  expect_identical(dim(data.frame(t = x)), dim(tibble::tibble(t = x)))
  expect_column(as.data.frame(tibble::tibble(id = 1:4, t = x))$t, x)
})

# Base functions that do not ask a column of this kind for its missing values
# or its text.  The tests pin what they do, so that a change is noticed, beside
# the way to get the answer.

test_that("na.omit() keeps a row whose partial time is missing", {
  withr::local_options(parttime.assume_tz_offset = 0)
  d <- data.frame(id = 1:4, t = pttm_values())
  expect_identical(is.na(d$t), c(FALSE, FALSE, TRUE, FALSE))

  expect_silent(kept <- na.omit(d))
  expect_identical(kept$id, 1:4)
  expect_null(attr(kept, "na.action"))

  # a missing value in a plain column is still seen
  d$value <- c(1, NA, 3, 4)
  expect_identical(na.omit(d)$id, c(1L, 3L, 4L))

  # the rows with a partial time are taken with `is.na()` of the column
  expect_identical(d[!is.na(d$t), ]$id, c(1L, 2L, 4L))
})

test_that("complete.cases() stops on a partial time column", {
  withr::local_options(parttime.assume_tz_offset = 0)
  d <- data.frame(id = 1:4, t = pttm_values())
  expect_error(complete.cases(d), "not all arguments have the same length", fixed = TRUE)

  # the rows that are complete, from the other columns and `is.na()`
  d$value <- c(1, NA, 3, 4)
  expect_identical(
    complete.cases(d[c("id", "value")]) & !is.na(d$t),
    c(TRUE, FALSE, FALSE, TRUE)
  )
})

test_that("as.matrix() stops on a partial time column, and takes its text", {
  withr::local_options(parttime.assume_tz_offset = 0)
  d <- data.frame(id = 1:4, t = pttm_values())
  expect_error(as.matrix(d), "do not match the length of object", fixed = TRUE)

  d$t <- as.character(d$t)
  expect_identical(
    as.matrix(d),
    cbind(
      id = c("1", "2", "3", "4"),
      t = c("2019", "2019-03-04T10:30:15", NA, "2019-03-04T10:30+05:30")
    )
  )
})
