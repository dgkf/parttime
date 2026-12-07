extreme_fields <- function(x) unname(vctrs::field(x, "pttm_mat"))

test_that("min() and max() of one element return it", {
  texts <- c("2019", "2019-03", "2019-03-04T05:06:07", "2019-03-04T05:06:07+02:00")
  for (text in texts) {
    x <- as.parttime(text)
    expect_identical(extreme_fields(max(x)), extreme_fields(x), info = text)
    expect_identical(extreme_fields(min(x)), extreme_fields(x), info = text)
    expect_identical(
      extreme_fields(max(x, na.rm = TRUE, na.warn = FALSE)),
      extreme_fields(x),
      info = text
    )
    expect_identical(
      extreme_fields(min(x, na.rm = TRUE, na.warn = FALSE)),
      extreme_fields(x),
      info = text
    )
    expect_s3_class(max(x, na.rm = TRUE, na.warn = FALSE), "partial_time")
    expect_identical(length(max(x, na.rm = TRUE, na.warn = FALSE)), 1L)
  }
})

test_that("na.rm on one element warns only of fields that are unknown", {
  expect_silent(max(as.parttime("2019-03-04T05:06:07"), na.rm = TRUE))
  expect_silent(min(as.parttime("2019-03-04T05:06:07"), na.rm = TRUE))
  expect_warning(
    max(as.parttime("2019-03"), na.rm = TRUE),
    "no non-missing arguments for parttime fields \"day\", \"hour\", \"min\" and \"sec\"",
    fixed = TRUE
  )
  expect_silent(max(as.parttime("2019-03"), na.rm = TRUE, na.warn = FALSE))
})

test_that("min() and max() of no values are missing, with a warning", {
  empty <- as.parttime(character(0))
  missing_fields <- matrix(NA_real_, nrow = 1, ncol = 7)

  expect_warning(out <- max(empty), "no non-missing arguments to max; returning NA", fixed = TRUE)
  expect_s3_class(out, "partial_time")
  expect_identical(length(out), 1L)
  expect_identical(is.na(out), TRUE)
  expect_identical(extreme_fields(out), missing_fields)

  expect_warning(out <- min(empty), "no non-missing arguments to min; returning NA", fixed = TRUE)
  expect_identical(is.na(out), TRUE)
  expect_identical(extreme_fields(out), missing_fields)

  expect_warning(out <- max(empty, na.rm = TRUE), "no non-missing arguments to max; returning NA", fixed = TRUE)
  expect_identical(is.na(out), TRUE)

  # every value missing leaves none once they are removed
  all_missing <- as.parttime(c(NA_character_, NA_character_))
  expect_warning(out <- max(all_missing, na.rm = TRUE), "no non-missing arguments to max; returning NA", fixed = TRUE)
  expect_identical(is.na(out), TRUE)
  expect_warning(out <- min(all_missing, na.rm = TRUE), "no non-missing arguments to min; returning NA", fixed = TRUE)
  expect_identical(is.na(out), TRUE)

  # not removed, a missing value is the answer and nothing is warned of
  expect_silent(out <- max(all_missing))
  expect_identical(is.na(out), TRUE)
  expect_silent(out <- min(as.parttime(NA_character_)))
  expect_identical(is.na(out), TRUE)
})

test_that("values level in every field they share do not stop na.rm", {
  x <- as.parttime(c("2017-01", "2017-01"))
  expect_identical(
    extreme_fields(max(x, na.rm = TRUE, na.warn = FALSE)),
    extreme_fields(x[1])
  )
  expect_identical(
    extreme_fields(min(x, na.rm = TRUE, na.warn = FALSE)),
    extreme_fields(x[1])
  )

  # a field unknown in every value is passed over for the next one
  x <- as.parttime(c("2003---15", "2003---16"), format = parse_cdisc_datetime)
  expect_identical(extreme_fields(max(x, na.rm = TRUE, na.warn = FALSE))[, 1:3], c(2003, NA, 16))
  expect_identical(extreme_fields(min(x, na.rm = TRUE, na.warn = FALSE))[, 1:3], c(2003, NA, 15))
  expect_identical(extreme_fields(max(x))[, 1:3], c(2003, NA, 16))
  expect_identical(extreme_fields(min(x))[, 1:3], c(2003, NA, 15))
})
