# One row for each value, in the order of the fields.
field_matrix <- function(...) {
  matrix(as.numeric(c(...)), ncol = 7, byrow = TRUE, dimnames = list(NULL, field_names))
}

plain <- function(x) crayon::strip_style(format(x, quote = FALSE))

# A matrix with its values stored as another type.
as_type <- function(m, type) {
  storage.mode(m) <- type
  m
}

test_that("a matrix with the fields in order casts to the values it holds", {
  withr::local_options(parttime.assume_tz_offset = 0)
  m <- field_matrix(
    2019, 5, 1, NA, NA, NA, 0,
    2020, 2, 29, 10, 30, 15.5, 5.5
  )
  x <- as.parttime(m)
  expect_true(is_partial_time(x))
  expect_identical(fields_of(x), m)
  expect_identical(plain(x), c("2019-05-01", "2020-02-29 10:30:15.500+05:30"))
})

test_that("the columns are found by name, in whatever order they come", {
  withr::local_options(parttime.assume_tz_offset = 0)
  m <- field_matrix(
    2019, 5, 1, NA, NA, NA, 0,
    2020, 2, 29, 10, 30, 15.5, 5.5
  )
  orders <- list(
    c("month", "year", "day", "hour", "min", "sec", "tzhour"),
    rev(field_names),
    c("tzhour", "sec", "year", "min", "month", "hour", "day")
  )
  for (order in orders) {
    x <- as.parttime(m[, order, drop = FALSE])
    expect_identical(fields_of(x), m, info = paste(order, collapse = " "))
    expect_identical(plain(x), c("2019-05-01", "2020-02-29 10:30:15.500+05:30"))
  }
})

test_that("an integer matrix is stored as doubles", {
  withr::local_options(parttime.assume_tz_offset = 0)
  m <- matrix(
    c(2019L, 5L, 1L, NA, NA, NA, 0L),
    ncol = 7, dimnames = list(NULL, field_names)
  )
  expect_identical(typeof(m), "integer")
  x <- as.parttime(m)
  expect_identical(typeof(fields_of(x)), "double")
  expect_identical(fields_of(x), field_matrix(2019, 5, 1, NA, NA, NA, 0))
})

test_that("a matrix with no rows and with one row casts", {
  withr::local_options(parttime.assume_tz_offset = 0)
  none <- field_matrix()
  expect_identical(dim(none), c(0L, 7L))
  expect_length(as.parttime(none), 0L)
  expect_identical(fields_of(as.parttime(none[, rev(field_names), drop = FALSE])), none)

  one <- field_matrix(NA, NA, NA, NA, NA, NA, NA)
  expect_identical(is.na(as.parttime(one)), TRUE)
  expect_identical(fields_of(as.parttime(one)), one)
})

test_that("a logical matrix that holds only NA casts to missing values", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # what `matrix(NA, ...)` makes
  missing <- matrix(NA, nrow = 2, ncol = 7, dimnames = list(NULL, field_names))
  expect_identical(typeof(missing), "logical")
  expect_silent(x <- as.parttime(missing))
  expect_identical(is.na(x), c(TRUE, TRUE))
  expect_identical(fields_of(x), as_type(missing, "double"))

  # in any order of its columns, and with no rows
  expect_silent(x <- as.parttime(missing[, rev(field_names), drop = FALSE]))
  expect_identical(fields_of(x), as_type(missing, "double"))
  expect_silent(x <- as.parttime(missing[0, , drop = FALSE]))
  expect_length(x, 0L)
  expect_identical(typeof(fields_of(x)), "double")
})

test_that("a matrix that is not numeric is refused", {
  m <- field_matrix(2019, 5, 1, NA, NA, NA, 0)
  expect_error(
    as.parttime(as_type(m, "character")),
    "A matrix cast to a partial_time must be numeric, and this one is character.",
    fixed = TRUE
  )
  # a logical matrix that holds a value is not a matrix of numbers
  expect_error(
    as.parttime(as_type(m, "logical")),
    "must be numeric, and this one is logical.",
    fixed = TRUE
  )
  one_value <- matrix(NA, nrow = 2, ncol = 7, dimnames = list(NULL, field_names))
  one_value[2, "year"] <- TRUE
  expect_error(
    as.parttime(one_value),
    "must be numeric, and this one is logical.",
    fixed = TRUE
  )
  expect_error(
    as.parttime(as_type(m, "complex")),
    "must be numeric, and this one is complex.",
    fixed = TRUE
  )
  # only a logical `NA` is taken for a missing number
  expect_error(
    as.parttime(matrix(NA_character_, nrow = 1, ncol = 7, dimnames = list(NULL, field_names))),
    "must be numeric, and this one is character.",
    fixed = TRUE
  )
})

test_that("a matrix whose columns are not the seven fields is refused", {
  m <- field_matrix(2019, 5, 1, NA, NA, NA, 0)
  needs <- paste0(
    "A matrix cast to a partial_time has one named column for each of \"year\", ",
    "\"month\", \"day\", \"hour\", \"min\", \"sec\" and \"tzhour\", in any order, but "
  )

  # missing names
  expect_error(
    as.parttime(m[, c("year", "month", "day"), drop = FALSE]),
    paste0(needs, "it has no \"hour\", \"min\", \"sec\" and \"tzhour\"."),
    fixed = TRUE
  )
  expect_error(
    as.parttime(unname(m)),
    paste0(needs, "its columns are not named."),
    fixed = TRUE
  )

  # duplicated names, with and without the seventh field squeezed out
  twice <- m
  colnames(twice)[2] <- "year"
  expect_error(
    as.parttime(twice),
    paste0(needs, "it has no \"month\"; it has more than one \"year\"."),
    fixed = TRUE
  )
  expect_error(
    as.parttime(cbind(m, year = 2020)),
    paste0(needs, "it has more than one \"year\"."),
    fixed = TRUE
  )

  # extra columns
  expect_error(
    as.parttime(cbind(m, week = 18, inclusive = 1)),
    paste0(needs, "it has \"week\" and \"inclusive\", which is not a field."),
    fixed = TRUE
  )
  misnamed <- m
  colnames(misnamed)[5] <- "minute"
  expect_error(
    as.parttime(misnamed),
    paste0(needs, "it has no \"min\"; it has \"minute\", which is not a field."),
    fixed = TRUE
  )
})
