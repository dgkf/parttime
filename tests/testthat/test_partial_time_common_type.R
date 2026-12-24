# Text written without an offset is read as UTC, the package default, whatever
# an earlier test file left in the option.
withr::local_options(parttime.assume_tz_offset = NULL)

# The classes that have a common type with a partial_time, and the same values
# as text.
ct_cases <- list(
  Date = list(
    value = as.Date(c("2021-03-04", "2022-05-06")),
    text = c("2021-03-04", "2022-05-06")
  ),
  POSIXct = list(
    value = as.POSIXct(c("2021-03-04 05:06:07", "2022-05-06 07:08:09"), tz = "UTC"),
    text = c("2021-03-04T05:06:07Z", "2022-05-06T07:08:09Z")
  )
)

test_that("the common type with a Date and a POSIXct is partial_time", {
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

test_that("c() of a partial_time and a Date or a POSIXct gives a partial_time", {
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

  # both classes at once
  out <- vctrs::vec_c(ct_cases$Date$value, x, ct_cases$POSIXct$value)
  expect_identical(
    field_matrix(out),
    field_matrix(as.parttime(c(ct_cases$Date$text, text, ct_cases$POSIXct$text)))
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

test_that("c() converts text when a partial_time comes first", {
  text <- c("2019", "2020-02")
  x <- as.parttime(text)

  out <- c(x, "2020")
  expect_s3_class(out, "partial_time")
  expect_identical(field_matrix(out), field_matrix(as.parttime(c(text, "2020"))))

  # several values, in the middle, and beside a Date
  out <- c(x[1], c("2021-03-04", "2022"), x[2], as.Date("2023-05-06"))
  expect_identical(
    field_matrix(out),
    field_matrix(as.parttime(c(text[1], "2021-03-04", "2022", text[2], "2023-05-06")))
  )
})

test_that("c() gives a missing value, with a warning, for text that does not parse", {
  x <- as.parttime("2019")

  expect_warning(out <- c(x, "bad"), "could not be parsed")
  expect_s3_class(out, "partial_time")
  expect_identical(is.na(out), c(FALSE, TRUE))
  expect_identical(field_matrix(out)[2, ], rep(NA_real_, 7))

  # the same result as as.parttime() on that text
  expect_warning(direct <- as.parttime(c("2020-02", "not a date")), "could not be parsed")
  expect_warning(out <- c(x, c("2020-02", "not a date")), "could not be parsed")
  expect_identical(is.na(out), c(FALSE, FALSE, TRUE))
  expect_identical(field_matrix(out)[-1, ], field_matrix(direct))
})

test_that("vctrs refuses to combine a partial_time with text", {
  x <- as.parttime(c("2019", "2020-02"))
  refused <- "vctrs_error_incompatible_type"

  expect_error(vctrs::vec_c(x, "2020"), class = refused)
  expect_error(vctrs::vec_c("2020", x), class = refused)
  expect_error(vctrs::vec_c(x, "bad"), class = refused)
  expect_error(vctrs::vec_c(x, NA_character_), class = refused)
  expect_error(vctrs::vec_c(x, character(0)), class = refused)
  expect_error(vctrs::vec_ptype2(x, "2020"), class = refused)
  expect_error(vctrs::vec_ptype2("2020", x), class = refused)
  expect_error(vctrs::vec_ptype_common(x, as.Date("2021-03-04"), "2020"), class = refused)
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
  expect_identical(length(vctrs::vec_c(as.Date(character(0)), empty)), 0L)

  expect_identical(is.na(c(x, NA_character_)), c(FALSE, FALSE, TRUE))
  expect_identical(is.na(c(x, as.Date(NA))), c(FALSE, FALSE, TRUE))
  expect_identical(is.na(c(x, as.POSIXct(NA, tz = "UTC"))), c(FALSE, FALSE, TRUE))
  expect_identical(is.na(vctrs::vec_c(as.Date(NA), x)), c(TRUE, FALSE, FALSE))
})

test_that("a class with no common type is still refused", {
  x <- as.parttime("2019")
  expect_error(c(x, 5), class = "vctrs_error_incompatible_type")
  expect_error(c(x, TRUE), class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_c(factor("a"), x), class = "vctrs_error_incompatible_type")
})

test_that("dplyr::bind_rows() combines a partial_time column with a Date or a POSIXct", {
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

test_that("dplyr refuses to combine a partial_time column with a text column", {
  skip_if_not_installed("dplyr")
  x <- as.parttime(c("2019", NA))
  text <- c("foo", "2020")
  refused <- "vctrs_error_incompatible_type"

  expect_error(dplyr::bind_rows(dplyr::tibble(a = x), dplyr::tibble(a = text)), class = refused)
  expect_error(dplyr::bind_rows(dplyr::tibble(a = text), dplyr::tibble(a = x)), class = refused)
  expect_error(dplyr::if_else(c(TRUE, FALSE), x, text), class = refused)
  expect_error(dplyr::if_else(c(TRUE, FALSE), text, x), class = refused)
  expect_error(dplyr::coalesce(x, text), class = refused)
  expect_error(dplyr::coalesce(text, x), class = refused)
})

test_that("a join of a partial_time key with a text key is refused", {
  skip_if_not_installed("dplyr")
  left <- dplyr::tibble(k = as.parttime(c("2019", NA)), v = 1:2)
  right <- dplyr::tibble(k = c("zz", "2019"), w = 1:2)
  refused <- "dplyr_error_join_incompatible_type"

  expect_error(dplyr::left_join(left, right, by = "k"), class = refused)
  expect_error(dplyr::left_join(right, left, by = "k"), class = refused)
  expect_error(dplyr::inner_join(left, right, by = "k"), class = refused)
  expect_error(dplyr::full_join(left, right, by = "k"), class = refused)
  expect_error(dplyr::semi_join(left, right, by = "k"), class = refused)
  expect_error(dplyr::anti_join(left, right, by = "k"), class = refused)
})

test_that("dplyr combines and joins a partial_time with a Date", {
  skip_if_not_installed("dplyr")
  x <- as.parttime(c("2019-03-04", NA))
  dates <- as.Date(c("2020-01-01", "2021-01-01"))

  expect_identical(
    field_matrix(dplyr::coalesce(x, dates)),
    field_matrix(as.parttime(c("2019-03-04", "2021-01-01")))
  )
  expect_identical(
    field_matrix(dplyr::if_else(c(FALSE, TRUE), x, dates)),
    field_matrix(as.parttime(c("2020-01-01", NA)))
  )

  # a missing key matches no date
  left <- dplyr::tibble(k = x, v = 1:2)
  right <- dplyr::tibble(k = as.Date(c("2019-03-04", "2020-01-01")), w = 1:2)
  out <- dplyr::left_join(left, right, by = "k")
  expect_s3_class(out$k, "partial_time")
  expect_identical(out$v, 1:2)
  expect_identical(out$w, c(1L, NA))
})

test_that("vec_cast, vec_ptype2 and vec_c support Date, POSIXct and POSIXlt", {
  pt <- parttime(2020)
  inputs <- list(
    Date = as.Date("2020-01-01"),
    POSIXct = as.POSIXct("2020-01-01 10:00:00", tz = "UTC"),
    POSIXlt = as.POSIXlt("2020-01-01 10:00:00", tz = "UTC")
  )
  expected_chars <- c(
    Date = "2020-01-01",
    POSIXct = "2020-01-01T10:00:00",
    POSIXlt = "2020-01-01T10:00:00"
  )

  for (nm in names(inputs)) {
    val <- inputs[[nm]]
    exp_char <- expected_chars[[nm]]

    casted <- vctrs::vec_cast(val, parttime())
    expect_s3_class(casted, "partial_time")
    expect_identical(as.character(casted), exp_char, info = nm)

    expect_s3_class(vctrs::vec_ptype2(pt, val), "partial_time")
    expect_s3_class(vctrs::vec_ptype2(val, pt), "partial_time")
    expect_identical(length(vctrs::vec_ptype2(pt, val)), 0L, info = nm)
    expect_identical(length(vctrs::vec_ptype2(val, pt)), 0L, info = nm)

    expect_identical(as.character(vctrs::vec_c(pt, val)), c("2020", exp_char), info = nm)
    expect_identical(as.character(vctrs::vec_c(val, pt)), c(exp_char, "2020"), info = nm)
    expect_identical(as.character(c(pt, val)), c("2020", exp_char), info = nm)
  }
})
