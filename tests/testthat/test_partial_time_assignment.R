test_that("partial_time assignment helpers mutate field data", {
  expect_silent(withr::with_options(list(parttime.assume_tz_offset = 0), {
    pttms <- as.parttime(iso8601_dates, warn = FALSE)
  }))

  # year
  expect_silent(year(pttms) <- 2000 - 1:15)
  expect_equal(unname(pttms[, "year"]), 2000 - 1:15)

  # month
  expect_silent(month(pttms) <- 0:14 %% 12 + 1)
  expect_equal(unname(pttms[, "month"]), 0:14 %% 12 + 1)

  # day
  expect_silent(day(pttms) <- 1:15 * 2)
  expect_equal(unname(pttms[, "day"]), 1:15 * 2)

  # hour
  expect_silent(hour(pttms) <- (1:15 * 3) %% 24)
  expect_equal(unname(pttms[, "hour"]), (1:15 * 3) %% 24)

  # minute
  expect_silent(minute(pttms) <- (1:15 * 4) %% 60)
  expect_equal(unname(pttms[, "min"]), (1:15 * 4) %% 60)

  # second
  expect_silent(second(pttms) <- (1:15 * 7.89) %% 60)
  expect_equal(unname(pttms[, "sec"]), (1:15 * 7.89) %% 60)

  # tz
  expect_silent(tz(pttms) <- 1:15 * 20)
  expect_equal(unname(pttms[, "tzhour"]), (1:15 * 20) / 60)
})

test_that("partial_time assignment with out-of-range values reflows fields", {
  pttm <- parttime(year = 2003, month = 4, day = 5)
  expect_equal(pttm[[1, "year"]], 2003)
  expect_equal(pttm[[1, "month"]], 4)
  expect_silent(pttm[[1, "month"]] <- 13)
  expect_equal(pttm[[1, "year"]], 2004)

  # expect that reflowing for leap days rolls into leap day
  pttm <- parttime(year = 2004, month = 2, day = 28, hour = 23)
  expect_true(lubridate::leap_year(pttm[[1, "year"]]))
  expect_silent(pttm[[1, "hour"]] <- 25)
  expect_equal(pttm[[1, "month"]], 2)
  expect_equal(pttm[[1, "day"]], 29)

  # expect that reflowing for non-leap days does not roll into a leap day
  pttm <- parttime(year = 2003, month = 2, day = 28, hour = 23)
  expect_false(lubridate::leap_year(pttm[[1, "year"]]))
  expect_silent(pttm[[1, "hour"]] <- 25)
  expect_equal(pttm[[1, "month"]], 3)
  expect_equal(pttm[[1, "day"]], 1)
})

assigned_fields <- function(x) unname(vctrs::field(x, "pttm_mat"))

test_that("x[] <- value assigns every element", {
  text <- c("2019", "2020-02", "2021-03-04")

  # one value, recycled
  x <- as.parttime(text)
  x[] <- as.parttime("2000-05")
  expect_s3_class(x, "partial_time")
  expect_identical(
    assigned_fields(x),
    assigned_fields(as.parttime(rep("2000-05", 3)))
  )

  # one value per element
  x <- as.parttime(text)
  x[] <- as.parttime(c("2001", "2002-02", "2003-03-03"))
  expect_identical(
    assigned_fields(x),
    assigned_fields(as.parttime(c("2001", "2002-02", "2003-03-03")))
  )

  # text is cast, as it is for x[i] <- value
  x <- as.parttime(text)
  x[] <- "1999"
  expect_identical(unname(x[, "year"]), c(1999, 1999, 1999))
  expect_identical(unname(x[, "month"]), c(NA_real_, NA_real_, NA_real_))

  # a missing value
  x <- as.parttime(text)
  x[] <- NA
  expect_identical(is.na(x), c(TRUE, TRUE, TRUE))
})

test_that("x[] <- value on an empty and a one-element vector", {
  x <- as.parttime(character(0))
  x[] <- as.parttime("2000")
  expect_s3_class(x, "partial_time")
  expect_identical(length(x), 0L)

  x <- as.parttime("2019-06")
  x[] <- as.parttime("2000-05")
  expect_identical(assigned_fields(x), assigned_fields(as.parttime("2000-05")))
})

test_that("x[] <- value refuses a value of another length", {
  x <- as.parttime(c("2019", "2020-02", "2021-03-04"))
  expect_error(x[] <- as.parttime(c("2001", "2002")), "recycle")
  expect_error(x[1:2] <- as.parttime(c("2001", "2002", "2003")), "recycle")
})

test_that("x[i] <- value assigns the elements base R would", {
  text <- c("2019", "2020-02", "2021-03-04", "2022")
  indices <- list(
    2L,
    c(1L, 3L),
    c(4, 1),
    -1L,
    c(-1L, -4L),
    -(1:4),
    c(TRUE, FALSE, TRUE, FALSE),
    c(FALSE, FALSE, FALSE, FALSE),
    TRUE,
    FALSE,
    integer(0),
    1:4
  )
  for (i in indices) {
    # one value, recycled
    x <- as.parttime(text)
    x[i] <- as.parttime("2000-05")
    expected <- text
    expected[i] <- "2000-05"
    expect_identical(
      assigned_fields(x),
      assigned_fields(as.parttime(expected)),
      info = deparse(i)
    )

    # one value per element assigned
    n <- length(seq_along(text)[i])
    value <- sprintf("19%02d-07", seq_len(n))
    x <- as.parttime(text)
    x[i] <- as.parttime(value)
    expected <- text
    expected[i] <- value
    expect_identical(
      assigned_fields(x),
      assigned_fields(as.parttime(expected)),
      info = deparse(i)
    )
  }
})

test_that("x[i] <- value refuses an index that names no element", {
  x <- as.parttime(c("2019", "2020-02", "2021-03-04"))
  value <- as.parttime("2000")
  expect_error(x[5] <- value, class = "vctrs_error_subscript_oob")
  expect_error(x[-5] <- value, class = "vctrs_error_subscript_oob")
  expect_error(x[NA_integer_] <- value, class = "vctrs_error_subscript_type")
  expect_error(x[c(TRUE, NA, FALSE)] <- value, class = "vctrs_error_subscript_type")
  expect_error(x[c(TRUE, FALSE)] <- value, class = "vctrs_error_subscript_size")
  expect_error(x[logical(0)] <- value, class = "vctrs_error_subscript_size")
  expect_error(x["a"] <- value, "unnamed vector")
  # nothing was assigned by the refused calls
  expect_identical(unname(x[, "year"]), c(2019, 2020, 2021))
})

test_that("a field is read and assigned on an empty vector", {
  x <- as.parttime(character(0))
  expect_identical(unname(x[, "month"]), numeric(0))
  x[, "month"] <- 3
  expect_identical(length(x), 0L)
})

test_that("x[[i]] <- value assigns one element", {
  x <- as.parttime(c("2019", "2020-02", "2021-03-04"))
  x[[2]] <- as.parttime("2000-05")
  expect_identical(
    assigned_fields(x),
    assigned_fields(as.parttime(c("2019", "2000-05", "2021-03-04")))
  )
})
