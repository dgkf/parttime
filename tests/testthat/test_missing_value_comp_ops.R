comparison_ops <- c("<", "<=", ">", ">=", "==", "!=")

# every way a value with no date and no time comes about
missing_parttimes <- function() {
  assigned <- as.parttime("2015-04-13")
  assigned[1] <- NA

  list(
    "parttime(NA)" = parttime(NA),
    "as.parttime(NA)" = as.parttime(NA),
    "as.parttime(NA_character_)" = as.parttime(NA_character_),
    "an offset alone" = parttime(tzhour = 2),
    "assigned NA" = assigned,
    "NA inside a vector" = as.parttime(c("2015-04-13", NA, "2016"))[2]
  )
}

plain <- function(x) {
  crayon::strip_style(format(x, quote = FALSE))
}

test_that("a comparison with a missing value is NA for every operator", {
  for (opt in list(0, NA)) {
    withr::local_options(parttime.assume_tz_offset = opt)
    y <- as.parttime("2015-04-13")
    missings <- missing_parttimes()

    for (how in names(missings)) {
      for (op in comparison_ops) {
        lhs <- do.call(op, list(missings[[how]], y))
        rhs <- do.call(op, list(y, missings[[how]]))
        both <- do.call(op, list(missings[[how]], missings[[how]]))

        expect_identical(as.logical(lhs), NA, info = paste(how, op, "value"))
        expect_identical(as.logical(rhs), NA, info = paste("value", op, how))
        expect_identical(as.logical(both), NA, info = paste(how, op, how))
      }
    }
  }
})

test_that("definitely() and possibly() leave a missing comparison as NA", {
  # They settle a comparison the values leave uncertain.  With a value missing
  # there is no comparison to settle, at any resolution.
  for (opt in list(0, NA)) {
    withr::local_options(parttime.assume_tz_offset = opt)
    y <- as.parttime("2015-04-13")
    missings <- missing_parttimes()

    for (how in names(missings)) {
      for (op in comparison_ops) {
        lhs <- do.call(op, list(missings[[how]], y))
        rhs <- do.call(op, list(y, missings[[how]]))

        expect_identical(definitely(lhs), NA, info = paste(how, op, "value"))
        expect_identical(possibly(lhs), NA, info = paste(how, op, "value"))
        expect_identical(definitely(rhs), NA, info = paste("value", op, how))
        expect_identical(possibly(rhs), NA, info = paste("value", op, how))
        expect_identical(definitely(lhs, by = "year"), NA, info = paste(how, op, "by year"))
        expect_identical(possibly(lhs, by = "year"), NA, info = paste(how, op, "by year"))
      }
    }
  }
})

test_that("a missing value does not disturb the comparisons beside it", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2015", "2016", NA, "2015"))
  y <- as.parttime(c("2016", NA, NA, "2015"))

  # 2015 is before 2016, and 2015 against itself is uncertain, which
  # definitely() and possibly() still settle
  expect_identical(as.logical(x < y), c(TRUE, NA, NA, NA))
  expect_identical(definitely(x < y), c(TRUE, NA, NA, FALSE))
  expect_identical(possibly(x < y), c(TRUE, NA, NA, TRUE))

  expect_identical(as.logical(x >= y), c(FALSE, NA, NA, NA))
  expect_identical(definitely(x >= y), c(FALSE, NA, NA, FALSE))
  expect_identical(possibly(x >= y), c(FALSE, NA, NA, TRUE))

  expect_identical(as.logical(x != y), c(TRUE, NA, NA, NA))
  expect_identical(definitely(x != y), c(TRUE, NA, NA, FALSE))
  expect_identical(possibly(x != y), c(TRUE, NA, NA, TRUE))

  expect_identical(as.logical(x == y), c(FALSE, NA, NA, NA))
  expect_identical(definitely(x == y), c(FALSE, NA, NA, FALSE))
  expect_identical(possibly(x == y), c(FALSE, NA, NA, TRUE))
})

test_that("comparing empty vectors gives an empty answer", {
  withr::local_options(parttime.assume_tz_offset = 0)
  none <- as.parttime(character(0))

  expect_identical(as.logical(none == none), logical(0))
  expect_identical(definitely(none == none), logical(0))
  expect_identical(possibly(none == none), logical(0))
})

test_that("a timespan with neither bound known is missing whatever its offset", {
  for (opt in list(0, NA)) {
    withr::local_options(parttime.assume_tz_offset = opt)
    x <- as.timespan(as.parttime(c("2015", NA, "2015-04-13")))

    expect_equal(is.na(x), c(FALSE, TRUE, FALSE))
    expect_equal(is.na(as.timespan(parttime(tzhour = 2))), TRUE)
    expect_equal(plain(as.timespan(parttime(NA))), "NA")

    # one known bound is enough to be present
    expect_equal(is.na(timespan("2015", NA)), FALSE)
    expect_equal(is.na(timespan(NA, "2015")), FALSE)
    expect_equal(is.na(timespan(character(0), character(0))), logical(0))
  }

  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.timespan(as.parttime(c("2015", NA, NA)))
  y <- as.timespan(as.parttime(c("2016", "2016", NA)))
  expect_identical(as.logical(x < y), c(TRUE, NA, NA))
  expect_identical(definitely(x < y), c(TRUE, NA, NA))
  expect_identical(possibly(x > y), c(FALSE, NA, NA))
})

test_that("extrema are NA with a missing value unless na.rm drops it", {
  for (opt in list(0, NA)) {
    withr::local_options(parttime.assume_tz_offset = opt)
    x <- vctrs::vec_c(
      parttime(NA),
      as.parttime("2015-04-13"),
      parttime(tzhour = 2),
      as.parttime("2014"),
      as.parttime(NA_character_)
    )
    y <- as.parttime(rep("2015-01", 5))

    expect_equal(is.na(min(x)), TRUE)
    expect_equal(is.na(max(x)), TRUE)
    expect_equal(plain(min(x, na.rm = TRUE, na.warn = FALSE)), "2014")
    expect_equal(plain(max(x, na.rm = TRUE, na.warn = FALSE)), "2015-04-13")

    # With no offset assumed, the end of "2014" and the start of "2015-01" can
    # each be up to a day either way, so `<` is NA for them, and base pmax()
    # keeps the value of its first argument where `<` cannot tell.
    later_of_fourth <- if (is.na(opt)) "2014" else "2015-01"

    expect_equal(plain(pmin(x, y)), c("NA", "2015-01", "NA", "2014", "NA"))
    expect_equal(plain(pmax(x, y)), c("NA", "2015-04-13", "NA", later_of_fourth, "NA"))
    expect_equal(
      plain(pmin(x, y, na.rm = TRUE)),
      c("2015-01", "2015-01", "2015-01", "2014", "2015-01")
    )
    expect_equal(
      plain(pmax(x, y, na.rm = TRUE)),
      c("2015-01", "2015-04-13", "2015-01", later_of_fourth, "2015-01")
    )
  }
})

test_that("sort() and order() place a missing value as base R does", {
  for (opt in list(0, NA)) {
    withr::local_options(parttime.assume_tz_offset = opt)
    x <- vctrs::vec_c(
      parttime(NA),
      as.parttime("2015-04-13"),
      parttime(tzhour = 2),
      as.parttime("2014"),
      as.parttime(NA_character_)
    )

    # order() puts missing values last, in their original order, unless told
    # otherwise; sort() drops them unless told where to put them
    expect_equal(order(x), c(4L, 2L, 1L, 3L, 5L))
    expect_equal(order(x, decreasing = TRUE), c(2L, 4L, 1L, 3L, 5L))
    expect_equal(order(x, na.last = FALSE), c(1L, 3L, 5L, 4L, 2L))
    expect_equal(order(x, na.last = NA), c(4L, 2L))

    expect_equal(plain(sort(x)), c("2014", "2015-04-13"))
    expect_equal(plain(sort(x, decreasing = TRUE)), c("2015-04-13", "2014"))
    expect_equal(plain(sort(x, na.last = TRUE)), c("2014", "2015-04-13", "NA", "NA", "NA"))
    expect_equal(plain(sort(x, na.last = FALSE)), c("NA", "NA", "NA", "2014", "2015-04-13"))
  }
})
