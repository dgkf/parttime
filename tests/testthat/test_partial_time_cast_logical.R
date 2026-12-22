withr::local_options(parttime.assume_tz_offset = 0, .local_envir = teardown_env())

test_that("a partial_time is not cast to a logical", {
  cases <- list(
    several = as.parttime(c("2019", NA, "2019-03-04T10:30:15")),
    one = as.parttime("2019"),
    missing = as.parttime(NA),
    empty = as.parttime(character(0))
  )
  for (nm in names(cases)) {
    x <- cases[[nm]]
    expect_error(
      vctrs::vec_cast(x, logical()),
      class = "vctrs_error_incompatible_type",
      info = nm
    )
    expect_error(as.logical(x), class = "vctrs_error_incompatible_type", info = nm)
  }
  expect_error(
    vctrs::vec_cast(cases$several, logical()),
    "Can't convert `cases$several` <partial_time> to <logical>",
    fixed = TRUE
  )
})

test_that("a partial_time is refused where a logical is asked for", {
  expect_error(
    as.parttime(as.Date("2019-03-01"), missing_day = as.parttime("2019")),
    "Can't convert `missing_day` <partial_time> to <logical>",
    fixed = TRUE
  )
})

test_that("ifelse() with a partial_time as its test stops", {
  # ifelse() asks its test for a logical
  for (x in list(as.parttime(c("2019", NA)), as.parttime("2019"), as.parttime(NA))) {
    expect_error(ifelse(x, "yes", "no"), class = "vctrs_error_incompatible_type")
  }
  x <- as.parttime(c("2019", NA))
  expect_identical(ifelse(is.na(x), "missing", "known"), c("known", "missing"))
})

test_that("a logical NA is still cast to a missing partial_time", {
  x <- as.parttime(c("2019", "2020"))
  expect_identical(is.na(vctrs::vec_cast(NA, x)), TRUE)
  expect_identical(is.na(vctrs::vec_c(x, NA)), c(FALSE, FALSE, TRUE))
  expect_identical(is.na(as.parttime(NA)), TRUE)
})

test_that("a resolution must name one column of the comparison", {
  cmp <- as.parttime("2019-05") < as.parttime("2020-05")
  bad <- list(c("year", "month"), character(0), 1.5, NA, NA_character_, "decade", 0, 8, TRUE, list("year"))
  for (by in bad) {
    expect_error(possibly(cmp, by = by), class = "parttime_invalid_argument")
    expect_error(definitely(cmp, by = by), class = "parttime_invalid_argument")
    expect_error(as.logical(cmp, res = by), class = "parttime_invalid_argument")
  }
  expect_identical(possibly(cmp, by = "year"), TRUE)
  expect_identical(definitely(cmp, by = 2L), TRUE)
  expect_identical(as.logical(cmp, res = 7), TRUE)
})
