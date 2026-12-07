# Text written without an offset is read as UTC, the package default, whatever
# an earlier test file left in the option.
withr::local_options(parttime.assume_tz_offset = NULL)

# What a partial_time is combined with, and the same values as text.
ct_cases <- list(
  character = list(
    value = c("2021-03-04", "2022"),
    text = c("2021-03-04", "2022")
  ),
  Date = list(
    value = as.Date(c("2021-03-04", "2022-05-06")),
    text = c("2021-03-04", "2022-05-06")
  ),
  POSIXct = list(
    value = as.POSIXct(c("2021-03-04 05:06:07", "2022-05-06 07:08:09"), tz = "UTC"),
    text = c("2021-03-04T05:06:07Z", "2022-05-06T07:08:09Z")
  )
)

test_that("the common type with text, a Date and a POSIXct is partial_time", {
  x <- as.parttime(c("2019", "2020-02"))
  empty <- as.parttime(character(0))
  for (case in ct_cases) {
    expect_identical(field_matrix(vctrs::vec_ptype2(x, case$value)), field_matrix(empty))
    expect_identical(field_matrix(vctrs::vec_ptype2(case$value, x)), field_matrix(empty))
    expect_s3_class(vctrs::vec_ptype2(x, case$value), "partial_time")
    expect_s3_class(vctrs::vec_ptype2(case$value, x), "partial_time")
    expect_s3_class(vctrs::vec_ptype_common(case$value, x), "partial_time")
  }
})

test_that("c() of a partial_time and another class gives a partial_time", {
  text <- c("2019", "2020-02")
  x <- as.parttime(text)
  for (name in names(ct_cases)) {
    case <- ct_cases[[name]]
    out <- c(x, case$value)
    expect_s3_class(out, "partial_time")
    expect_identical(field_matrix(out), field_matrix(as.parttime(c(text, case$text))), info = name)

    # in the middle, and more than once
    out <- c(x[1], case$value, x[2], case$value[1])
    expect_identical(
      field_matrix(out),
      field_matrix(as.parttime(c(text[1], case$text, text[2], case$text[1]))),
      info = name
    )
  }
})

test_that("vctrs::vec_c() gives a partial_time in either order", {
  text <- c("2019", "2020-02")
  x <- as.parttime(text)
  for (name in names(ct_cases)) {
    case <- ct_cases[[name]]
    out <- vctrs::vec_c(x, case$value)
    expect_s3_class(out, "partial_time")
    expect_identical(field_matrix(out), field_matrix(as.parttime(c(text, case$text))), info = name)

    out <- vctrs::vec_c(case$value, x)
    expect_s3_class(out, "partial_time")
    expect_identical(field_matrix(out), field_matrix(as.parttime(c(case$text, text))), info = name)
  }

  # every class at once
  out <- vctrs::vec_c(ct_cases$Date$value, x, ct_cases$character$value, ct_cases$POSIXct$value)
  expect_identical(
    field_matrix(out),
    field_matrix(as.parttime(c(
      ct_cases$Date$text, text, ct_cases$character$text, ct_cases$POSIXct$text
    )))
  )
})

test_that("the values are converted as as.parttime() converts them", {
  x <- as.parttime("2019")
  for (name in names(ct_cases)) {
    case <- ct_cases[[name]]
    expect_identical(
      field_matrix(c(x, case$value))[-1, , drop = FALSE],
      field_matrix(as.parttime(case$value)),
      info = name
    )
  }

  # a POSIXct keeps the offset it has at that instant
  est <- as.POSIXct("2021-01-15 10:00:00", tz = "Etc/GMT+5")
  expect_identical(field_matrix(c(x, est))[2, ], c(2021, 1, 15, 10, 0, 0, -5))
  # a Date has no time of day
  expect_identical(
    field_matrix(c(x, as.Date("2021-03-04")))[2, ],
    c(2021, 3, 4, NA, NA, NA, 0)
  )
})

test_that("text that does not parse is missing, with the warning of as.parttime()", {
  x <- as.parttime("2019")
  expect_warning(direct <- as.parttime(c("2020-02", "not a date")), "could not be parsed")
  expect_warning(out <- c(x, c("2020-02", "not a date")), "could not be parsed")
  expect_identical(is.na(out), c(FALSE, FALSE, TRUE))
  expect_identical(field_matrix(out)[-1, ], field_matrix(direct))

  expect_warning(out <- vctrs::vec_c("not a date", x), "could not be parsed")
  expect_identical(is.na(out), c(TRUE, FALSE))
})

test_that("empty, one-element and missing values combine", {
  x <- as.parttime(c("2019", "2020-02"))
  empty <- as.parttime(character(0))

  expect_identical(field_matrix(c(x, character(0))), field_matrix(x))
  expect_identical(field_matrix(c(x, as.Date(character(0)))), field_matrix(x))
  expect_identical(field_matrix(c(empty, "2021")), field_matrix(as.parttime("2021")))
  expect_s3_class(c(empty, character(0)), "partial_time")
  expect_identical(length(c(empty, character(0))), 0L)
  expect_s3_class(vctrs::vec_c(as.Date(character(0)), empty), "partial_time")

  expect_identical(is.na(c(x, NA_character_)), c(FALSE, FALSE, TRUE))
  expect_identical(is.na(c(x, as.Date(NA))), c(FALSE, FALSE, TRUE))
  expect_identical(is.na(c(x, as.POSIXct(NA, tz = "UTC"))), c(FALSE, FALSE, TRUE))
  expect_identical(is.na(vctrs::vec_c(NA_character_, x)), c(TRUE, FALSE, FALSE))
})

test_that("a class with no common type is still refused", {
  x <- as.parttime("2019")
  expect_error(c(x, 5), class = "vctrs_error_incompatible_type")
  expect_error(c(x, TRUE), class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_c(factor("a"), x), class = "vctrs_error_incompatible_type")
})

test_that("dplyr::bind_rows() combines a partial_time column with the other classes", {
  skip_if_not_installed("dplyr")
  text <- c("2019", "2020-02")
  top <- dplyr::tibble(id = 1:2, when = as.parttime(text))
  for (name in names(ct_cases)) {
    case <- ct_cases[[name]]
    bottom <- dplyr::tibble(id = 3:4, when = case$value)

    out <- dplyr::bind_rows(top, bottom)
    expect_s3_class(out$when, "partial_time")
    expect_identical(out$id, 1:4)
    expect_identical(field_matrix(out$when), field_matrix(as.parttime(c(text, case$text))), info = name)

    out <- dplyr::bind_rows(bottom, top)
    expect_s3_class(out$when, "partial_time")
    expect_identical(out$id, c(3L, 4L, 1L, 2L))
    expect_identical(field_matrix(out$when), field_matrix(as.parttime(c(case$text, text))), info = name)
  }

  # two data frames that both hold partial_times
  out <- dplyr::bind_rows(top, dplyr::tibble(id = 3L, when = as.parttime("2021-03-04")))
  expect_identical(field_matrix(out$when), field_matrix(as.parttime(c(text, "2021-03-04"))))
})
