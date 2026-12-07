# Text written without an offset is read as UTC, the package default, whatever
# an earlier test file left in the option.
withr::local_options(parttime.assume_tz_offset = NULL)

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

# Complete values whose order as written differs from their order in time.
# `utc` is the same instant written in UTC, worked out by hand.
extreme_offset_cases <- rbind(
  data.frame(text = "2020-01-01T10:00:00+05:00", utc = "2020-01-01 05:00:00"),
  data.frame(text = "2020-01-01T08:00:00Z", utc = "2020-01-01 08:00:00"),
  data.frame(text = "2019-12-31T23:00:00-05:00", utc = "2020-01-01 04:00:00"),
  data.frame(text = "2020-01-01T03:00:00Z", utc = "2020-01-01 03:00:00"),
  data.frame(text = "2020-01-01T00:30:00+05:30", utc = "2019-12-31 19:00:00"),
  data.frame(text = "2019-12-31T20:15:00-05:45", utc = "2020-01-01 02:00:00"),
  data.frame(text = "2020-01-01T12:00:00+14:00", utc = "2019-12-31 22:00:00"),
  data.frame(text = "2019-12-31T13:00:00-12:00", utc = "2020-01-01 01:00:00")
)
extreme_offset_cases$instant <- as.POSIXct(extreme_offset_cases$utc, tz = "UTC")

test_that("min(), max() and range() follow the time denoted, not the time written", {
  cases <- extreme_offset_cases
  x <- as.parttime(cases$text)

  # every pair, in both orders, and the whole vector
  pairs <- expand.grid(i = seq_along(x), j = seq_along(x))
  pairs <- pairs[pairs$i != pairs$j, ]
  for (k in seq_len(nrow(pairs))) {
    i <- pairs$i[k]
    j <- pairs$j[k]
    later <- if (cases$instant[i] > cases$instant[j]) i else j
    earlier <- if (later == i) j else i
    info <- paste(cases$text[i], cases$text[j])
    expect_identical(extreme_fields(max(x[c(i, j)])), extreme_fields(x[later]), info = info)
    expect_identical(extreme_fields(min(x[c(i, j)])), extreme_fields(x[earlier]), info = info)
    expect_identical(extreme_fields(max(x[i], x[j])), extreme_fields(x[later]), info = info)
    expect_identical(
      extreme_fields(max(x[c(i, j)], na.rm = TRUE)),
      extreme_fields(x[later]),
      info = info
    )
    expect_identical(
      extreme_fields(range(x[c(i, j)])),
      extreme_fields(x[c(earlier, later)]),
      info = info
    )
  }

  expect_identical(extreme_fields(max(x)), extreme_fields(x[which.max(cases$instant)]))
  expect_identical(extreme_fields(min(x)), extreme_fields(x[which.min(cases$instant)]))
  expect_identical(
    extreme_fields(range(x)),
    extreme_fields(x[c(which.min(cases$instant), which.max(cases$instant))])
  )
})

test_that("the example of the review: 23:00-05:00 is later than 03:00Z", {
  x <- as.parttime(c("2020-01-01T03:00Z", "2019-12-31T23:00-05:00"))
  expect_identical(extreme_fields(max(x)), extreme_fields(x[2]))
  expect_identical(extreme_fields(min(x)), extreme_fields(x[1]))
  # the result keeps the offset it was written with
  expect_identical(extreme_fields(max(x))[, c(4, 7)], c(23, -5))
})

test_that("min() and max() agree with `<` on complete values", {
  x <- as.parttime(extreme_offset_cases$text)
  largest <- rep(max(x), length(x))
  smallest <- rep(min(x), length(x))
  expect_identical(as.logical(largest < x), rep(FALSE, length(x)))
  expect_identical(as.logical(x < smallest), rep(FALSE, length(x)))
})

test_that("a value with an unknown offset is compared as written", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c(
    "2020-01-01T06:00:00",
    "2020-01-01T10:00:00+05:00",
    "2020-01-01T07:00:00Z",
    "2020-01-01T09:30:00"
  ))
  expect_identical(extreme_fields(x)[, 7], c(NA, 5, 0, NA))
  expect_identical(extreme_fields(max(x)), extreme_fields(x[4]))
  expect_identical(extreme_fields(min(x)), extreme_fields(x[2]))
  expect_identical(extreme_fields(max(x[1:3])), extreme_fields(x[3]))
  expect_identical(extreme_fields(min(x[c(1, 3, 4)])), extreme_fields(x[1]))
})

test_that("range() is min() then max()", {
  x <- as.parttime(c("2019", "2018", "2019-02", "2018-03"))
  expect_identical(extreme_fields(range(x)), extreme_fields(c(min(x), max(x))))
  expect_identical(
    extreme_fields(range(x, na.rm = TRUE, na.warn = FALSE)),
    extreme_fields(c(
      min(x, na.rm = TRUE, na.warn = FALSE),
      max(x, na.rm = TRUE, na.warn = FALSE)
    ))
  )
  expect_identical(extreme_fields(range(x[1], x[2])), extreme_fields(x[c(2, 1)]))
  expect_s3_class(range(x), "partial_time")
  expect_identical(length(range(x)), 2L)

  # one element, a missing value, and no values
  one <- as.parttime("2019-03-04T05:06:07")
  expect_identical(extreme_fields(range(one)), extreme_fields(one[c(1, 1)]))
  expect_identical(is.na(range(as.parttime(c("2019", NA)))), c(TRUE, TRUE))
  expect_identical(
    extreme_fields(range(as.parttime(c("2019-03-04T05:06:07", NA)), na.rm = TRUE)),
    extreme_fields(one[c(1, 1)])
  )
  warned <- testthat::capture_warnings(out <- range(as.parttime(character(0))))
  expect_identical(is.na(out), c(TRUE, TRUE))
  expect_identical(warned, c(
    "no non-missing arguments to min; returning NA",
    "no non-missing arguments to max; returning NA"
  ))

  # the warning for fields unknown in every value is given once
  expect_warning(range(as.parttime(c("2019-03", "2019-04")), na.rm = TRUE), "leaving as NA")
})

test_that("an unknown field is a missing value to min() and max()", {
  x <- as.parttime(c("2019", "2018", "2019-02", "2018-03"))

  # not removed, the value that says least wins among those level so far
  expect_identical(extreme_fields(max(x)), extreme_fields(x[1]))
  expect_identical(extreme_fields(min(x)), extreme_fields(x[2]))

  # removed, the values that have the field are compared
  expect_identical(extreme_fields(max(x, na.rm = TRUE, na.warn = FALSE)), extreme_fields(x[3]))
  expect_identical(extreme_fields(min(x, na.rm = TRUE, na.warn = FALSE)), extreme_fields(x[4]))

  # min() and max() agree on values that differ only in how much they say
  y <- as.parttime(c("2019-02", "2019", "2019-02-03"))
  expect_identical(extreme_fields(max(y)), extreme_fields(y[2]))
  expect_identical(extreme_fields(min(y)), extreme_fields(y[2]))
  expect_identical(extreme_fields(max(y, na.rm = TRUE, na.warn = FALSE)), extreme_fields(y[3]))
  expect_identical(extreme_fields(min(y, na.rm = TRUE, na.warn = FALSE)), extreme_fields(y[3]))

  # a known field that differs decides before an unknown one is reached
  z <- as.parttime(c("2019-05", "2020-01-01", "2018"))
  expect_identical(extreme_fields(max(z)), extreme_fields(z[2]))
  expect_identical(extreme_fields(min(z)), extreme_fields(z[3]))
})

is_element <- function(i, x, out) identical(extreme_fields(out), extreme_fields(x[i]))

test_that("the result of min() and max() is one of the values given", {
  x <- as.parttime(c("2019-12", "2019-03-04T05:06:07", "2019"))
  for (na.rm in c(FALSE, TRUE)) {
    for (out in list(max(x, na.rm = na.rm, na.warn = FALSE), min(x, na.rm = na.rm, na.warn = FALSE))) {
      matches <- vapply(seq_along(x), is_element, logical(1), x = x, out = out)
      expect_identical(sum(matches), 1L)
    }
  }
})

test_that("the example in the help of max() runs and gives a value", {
  x <- as.parttime(c("2019", "2018", "2019-02", "2018-03"))
  expect_silent(out <- max(x))
  expect_identical(is.na(out), FALSE)
  expect_identical(extreme_fields(out)[, 1:2], c(2019, NA))
})
