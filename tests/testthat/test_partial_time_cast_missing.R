missing_rows <- function(n) matrix(NA_real_, nrow = n, ncol = 7)

test_that("a missing value cast to a partial_time carries no offset", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(field_matrix(as.parttime(NA)), missing_rows(1))
    expect_equal(field_matrix(as.parttime(c(NA, NA))), missing_rows(2))
    expect_equal(field_matrix(as.parttime(logical(0))), missing_rows(0))
    expect_equal(field_matrix(as.parttime(NULL)), missing_rows(0))
  })
  withr::with_options(list(parttime.assume_tz_offset = 120), {
    expect_equal(field_matrix(as.parttime(NA)), missing_rows(1))
  })
})

test_that("each way of making a missing value gives the same value", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime("2015-04-13T10:30")
    expected <- rbind(field_matrix(x), missing_rows(1))

    expect_equal(field_matrix(c(x, NA)), expected)
    expect_equal(field_matrix(vctrs::vec_c(x, NA)), expected)
    expect_equal(field_matrix(c(x, as.parttime(NA))), expected)
    expect_equal(field_matrix(vctrs::vec_init(x, 1)), missing_rows(1))

    y <- c(x, x)
    y[2] <- NA
    expect_equal(field_matrix(y), expected)
  })
})

test_that("dplyr::bind_rows() fills a missing partial_time column with no offset", {
  skip_if_not_installed("dplyr")
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime("2015-04-13T10:30")
    expected <- rbind(field_matrix(x), missing_rows(1))

    with_x <- dplyr::tibble(a = 1, x = x)
    without_x <- dplyr::tibble(a = 2)
    expect_equal(field_matrix(dplyr::bind_rows(with_x, without_x)$x), expected)
  })
})

test_that("a list is not a missing value, even one holding NA", {
  for (x in list(list(NA), list(), list(NA, NA), list(NULL))) {
    expect_error(as.parttime(x), class = "vctrs_error_incompatible_type")
  }
})
