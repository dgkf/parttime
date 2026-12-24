# Text written without an offset is read as UTC, the package default, whatever
# an earlier test file left in the option.
withr::local_options(parttime.assume_tz_offset = NULL)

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

test_that("x[] <- value assigns every element", {
  text <- c("2019", "2020-02", "2021-03-04")

  # one value, recycled
  x <- as.parttime(text)
  x[] <- as.parttime("2000-05")
  expect_s3_class(x, "partial_time")
  expect_identical(
    field_matrix(x),
    field_matrix(as.parttime(rep("2000-05", 3)))
  )

  # one value per element
  x <- as.parttime(text)
  x[] <- as.parttime(c("2001", "2002-02", "2003-03-03"))
  expect_identical(
    field_matrix(x),
    field_matrix(as.parttime(c("2001", "2002-02", "2003-03-03")))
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
  expect_identical(field_matrix(x), field_matrix(as.parttime("2000-05")))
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
      field_matrix(x),
      field_matrix(as.parttime(expected)),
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
      field_matrix(x),
      field_matrix(as.parttime(expected)),
      info = deparse(i)
    )
  }
})

test_that("x[i] <- value refuses an index that names no element", {
  x <- as.parttime(c("2019", "2020-02", "2021-03-04"))
  value <- as.parttime("2000")
  expect_error(x[-5] <- value, class = "vctrs_error_subscript_oob")
  expect_error(x[c(-1, 5)] <- value, class = "vctrs_error_subscript_type")
  expect_error(x[c(1, NA, 5)] <- value, class = "vctrs_error_subscript_type")
  expect_error(x[4.5] <- value, class = "vctrs_error_subscript_type")
  expect_error(x[Inf] <- value, class = "vctrs_error_subscript_type")
  expect_error(x[c(TRUE, FALSE, TRUE, TRUE)] <- value, class = "vctrs_error_subscript_size")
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
    field_matrix(x),
    field_matrix(as.parttime(c("2019", "2000-05", "2021-03-04")))
  )
})

test_that("a positive index past the end extends the vector", {
  text <- c("2019", "2020-02", "2021-03-04")

  # one past the end
  x <- as.parttime(text)
  x[4] <- as.parttime("2000-05")
  expect_s3_class(x, "partial_time")
  expect_identical(length(x), 4L)
  expect_identical(field_matrix(x), field_matrix(as.parttime(c(text, "2000-05"))))

  # several past the end with a gap: the elements in between are missing
  x <- as.parttime(text)
  x[c(5, 7)] <- as.parttime(c("2001", "2002-02"))
  expect_identical(length(x), 7L)
  expect_identical(is.na(x), c(FALSE, FALSE, FALSE, TRUE, FALSE, TRUE, FALSE))
  expect_identical(
    field_matrix(x),
    field_matrix(as.parttime(c(text, NA, "2001", NA, "2002-02")))
  )

  # one value recycled over a run that starts at the end
  x <- as.parttime(text)
  x[4:6] <- as.parttime("1999")
  expect_identical(field_matrix(x), field_matrix(as.parttime(c(text, rep("1999", 3)))))

  # an index inside the vector together with one past the end
  x <- as.parttime(text)
  x[c(1, 5)] <- as.parttime(c("2001", "2002-02"))
  expect_identical(
    field_matrix(x),
    field_matrix(as.parttime(c("2001", text[2:3], NA, "2002-02")))
  )

  # x[[i]] <- value extends too
  x <- as.parttime(text)
  x[[5]] <- as.parttime("2000-05")
  expect_identical(field_matrix(x), field_matrix(as.parttime(c(text, NA, "2000-05"))))
})

test_that("assignment past the end of an empty and a one-element vector", {
  x <- as.parttime(character(0))
  x[1] <- as.parttime("2000-05")
  expect_identical(field_matrix(x), field_matrix(as.parttime("2000-05")))

  x <- as.parttime(character(0))
  x[2] <- as.parttime("2000-05")
  expect_identical(length(x), 2L)
  expect_identical(is.na(x), c(TRUE, FALSE))
  expect_identical(field_matrix(x), field_matrix(as.parttime(c(NA, "2000-05"))))

  x <- as.parttime("2019")
  x[3] <- NA
  expect_identical(length(x), 3L)
  expect_identical(is.na(x), c(FALSE, TRUE, TRUE))
})

test_that("text and a Date are converted when assigned past the end", {
  text <- c("2019", "2020-02")

  x <- as.parttime(text)
  x[4] <- "2021-03-04"
  expect_identical(field_matrix(x), field_matrix(as.parttime(c(text, NA, "2021-03-04"))))

  x <- as.parttime(text)
  x[3:4] <- as.Date(c("2021-03-04", "2022-05-06"))
  expect_identical(
    field_matrix(x),
    field_matrix(as.parttime(c(text, "2021-03-04", "2022-05-06")))
  )
})

test_that("assignment past the end gives what base R gives for a Date", {
  dates <- as.Date(c("2020-01-01", "2020-01-02"))
  new <- as.Date(c("2021-03-04", "2022-05-06"))

  # base R: length 5, the third and fourth missing
  expected <- dates
  expected[5] <- new[1]
  expect_identical(
    expected,
    as.Date(c("2020-01-01", "2020-01-02", NA, NA, "2021-03-04"))
  )

  indices <- list(3L, 5L, c(4, 6), c(1, 4), 3:4, c(0, 5), c(6, 3), 2L)
  for (i in indices) {
    for (value in list(new[1], new)) {
      if (length(value) > 1 && length(i[i > 0]) != length(value)) next
      expected <- dates
      expected[i] <- value
      x <- as.parttime(dates)
      x[i] <- as.parttime(value)
      expect_identical(
        field_matrix(x),
        field_matrix(as.parttime(expected)),
        info = paste(deparse(i), length(value))
      )
    }
  }
})

test_that("rbind() of data frames with a partial_time column", {
  first <- data.frame(v = 1:2)
  first$t <- as.parttime(c("2019", "2020-02"))
  second <- data.frame(v = 3:5)
  second$t <- as.parttime(c("2021", "2022-03", "2023-04-05"))
  third <- data.frame(v = 6L)
  third$t <- as.parttime(NA_character_)

  # the column is the vector itself, not its fields
  expect_identical(names(first), c("v", "t"))
  expect_s3_class(first$t, "partial_time")

  out <- rbind(first, second)
  expect_identical(dim(out), c(5L, 2L))
  expect_identical(out$v, 1:5)
  expect_s3_class(out$t, "partial_time")
  expect_identical(
    field_matrix(out$t),
    field_matrix(as.parttime(c("2019", "2020-02", "2021", "2022-03", "2023-04-05")))
  )

  out <- rbind(first, second, third)
  expect_identical(out$v, 1:6)
  expect_identical(
    field_matrix(out$t),
    field_matrix(as.parttime(c("2019", "2020-02", "2021", "2022-03", "2023-04-05", NA)))
  )

  # one data frame, and one with no rows
  expect_identical(field_matrix(rbind(first)$t), field_matrix(first$t))
  out <- rbind(first[0, ], second)
  expect_identical(out$v, 3:5)
  expect_identical(field_matrix(out$t), field_matrix(second$t))
})

test_that("rbind() of data frames made with data.frame(t = <partial_time>)", {
  x <- as.parttime(c("2019", "2020-02-03T10:30:00+05:30"))
  y <- as.parttime(c("2021", NA, "2023-04-05"))

  out <- rbind(data.frame(v = 1:2, t = x), data.frame(v = 3:5, t = y))
  expect_identical(dim(out), c(5L, 2L))
  expect_identical(names(out), c("v", "t"))
  expect_identical(out$v, 1:5)
  expect_s3_class(out$t, "partial_time")
  expect_identical(field_matrix(out$t), field_matrix(c(x, y)))
  expect_identical(is.na(out$t), c(FALSE, FALSE, FALSE, TRUE, FALSE))

  # a data frame with no rows, and with one
  out <- rbind(data.frame(v = integer(0), t = x[0]), data.frame(v = 3:5, t = y))
  expect_identical(dim(out), c(3L, 2L))
  expect_identical(field_matrix(out$t), field_matrix(y))
  out <- rbind(data.frame(v = 1L, t = x[1]), data.frame(v = 2L, t = y[2]))
  expect_identical(dim(out), c(2L, 2L))
  expect_identical(field_matrix(out$t), field_matrix(c(x[1], y[2])))
})

test_that("x[i] <- value works when value comes from an unnamed matrix", {
  v <- as.parttime(cbind(
    year = 2020, month = 1, day = 1,
    hour = NA, min = NA, sec = NA, tzhour = 0
  ))

  x <- as.parttime(c("2019", "2021"))
  x[1] <- v
  expect_identical(as.character(x), c("2020-01-01", "2021"))

  x <- as.parttime(c("2019", "2021"))
  x[[1]] <- v
  expect_identical(as.character(x), c("2020-01-01", "2021"))

  x <- as.parttime(c("2019", "2021"))
  expect_identical(as.character(pmax(x, v)), c("2020-01-01", "2021"))
  expect_identical(as.character(pmin(x, v)), c("2019", "2020-01-01"))

  # Direct assignment when the internal matrix of `value` has NULL rownames
  raw_v <- new_partial_time(matrix(
    c(2020, 1, 1, NA, NA, NA, 0),
    nrow = 1,
    dimnames = list(NULL, field_names)
  ))
  expect_null(rownames(vctrs::field(raw_v, "pttm_mat")))
  x <- as.parttime(c("2019", "2021"))
  x[1] <- raw_v
  expect_identical(as.character(x), c("2020-01-01", "2021"))
})

test_that("x[i, j] <- value rejects non-numeric values with reflow TRUE and FALSE", {
  bad_values <- list(
    character = "3",
    factor = factor("3"),
    list = list(3),
    logical = TRUE
  )

  for (reflow in c(TRUE, FALSE)) {
    for (nm in names(bad_values)) {
      x <- as.parttime(c("2019-01", "2020-02"))
      expect_error(
        x[1, "month", reflow = reflow] <- bad_values[[nm]],
        regexp = "`value`",
        class = "parttime_invalid_field_type",
        info = paste(nm, "reflow =", reflow)
      )
      expect_identical(typeof(as.matrix(x)), "double", info = paste(nm, "reflow =", reflow))
      expect_identical(as.character(x), c("2019-01", "2020-02"), info = paste(nm, "reflow =", reflow))
    }
  }

  # Logical NA and numeric opt-out with reflow = FALSE remain allowed
  x <- as.parttime(c("2019-01", "2020-02"))
  x[1, "month", reflow = FALSE] <- NA
  expect_identical(typeof(as.matrix(x)), "double")
  expect_identical(unname(x[, "month"]), c(NA_real_, 2))

  x[1, "month", reflow = FALSE] <- 15
  expect_identical(typeof(as.matrix(x)), "double")
  expect_identical(unname(x[, "month"]), c(15, 2))
})

test_that("x[i, j] <- NA clears tzhour when no date or time field remains", {
  for (reflow in c(TRUE, FALSE)) {
    x <- as.parttime("2019")
    x[1, "year", reflow = reflow] <- NA
    expect_identical(is.na(x), TRUE, info = reflow)
    expect_identical(vctrs::vec_detect_missing(x), TRUE, info = reflow)
    expect_identical(unname(x[, "tzhour"]), NA_real_, info = reflow)
    expect_identical(fields_of(x), fields_of(as.parttime(NA_character_)), info = reflow)
  }

  y <- as.parttime(c("2019", "2020-03"))
  y[1, "year"] <- NA
  expect_identical(is.na(y), c(TRUE, FALSE))
  expect_identical(vctrs::vec_detect_missing(y), c(TRUE, FALSE))
  expect_identical(unname(y[, "tzhour"]), c(NA_real_, 0))

  z <- as.parttime("2019")
  z[[1, "year"]] <- NA
  expect_identical(is.na(z), TRUE)
  expect_identical(vctrs::vec_detect_missing(z), TRUE)
  expect_identical(unname(z[, "tzhour"]), NA_real_)
})
