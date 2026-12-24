fields <- c("year", "month", "day", "hour", "min", "sec", "tzhour")

# a parsed matrix without its marks of the rows judged impossible and of the
# weeks that kept no field
unmarked <- function(m) {
  attr(m, "impossible") <- NULL
  attr(m, "unresolved_week") <- NULL
  m
}

no_rows <- matrix(numeric(0), nrow = 0, ncol = 7, dimnames = list(NULL, fields))

test_that("no text is parsed to a matrix with no rows", {
  expect_identical(
    parse_to_parttime_matrix(character(0), regex = "(?<year>\\d{4})-(?<month>\\d{2})"),
    matrix(character(0), nrow = 0, ncol = 2, dimnames = list(NULL, c("year", "month")))
  )
  expect_identical(
    colnames(parse_to_parttime_matrix(character(0))),
    colnames(parse_to_parttime_matrix("2019"))
  )
  expect_identical(nrow(parse_to_parttime_matrix(character(0))), 0L)

  # the rows read and judged impossible are marked, here none
  no_rows_marked <- structure(no_rows, impossible = logical(0))
  expect_identical(
    parse_iso8601_datetime(character(0)),
    structure(no_rows_marked, unresolved_week = logical(0))
  )
  expect_identical(parse_cdisc_datetime(character(0)), no_rows_marked)
  expect_identical(
    dim(parse_iso8601_datetime_as_timespan(character(0))),
    c(0L, 8L, 2L)
  )
})

test_that("a missing value is parsed to a row that is missing throughout", {
  # no offset is assumed, so that a row holds only what its text states
  withr::local_options(parttime.assume_tz_offset = NA)
  for (parser in list(parse_iso8601_datetime, parse_cdisc_datetime)) {
    expect_silent(m <- parser(NA_character_))
    expect_identical(attr(m, "impossible"), FALSE)
    m <- unmarked(m)
    expect_identical(unname(m), matrix(NA_real_, nrow = 1, ncol = 7))
    expect_identical(colnames(m), fields)

    expect_silent(m <- unmarked(parser(c("2019", NA, "2020-03"))))
    expect_identical(
      unname(m),
      rbind(
        c(2019, NA, NA, NA, NA, NA, NA),
        rep(NA_real_, 7),
        c(2020, 3, NA, NA, NA, NA, NA)
      )
    )
  }
})

test_that("one value is parsed to one row", {
  withr::local_options(parttime.assume_tz_offset = NA)
  for (parser in list(parse_iso8601_datetime, parse_cdisc_datetime)) {
    expect_identical(
      unname(unmarked(parser("2019-03-04T05:06:07"))),
      rbind(c(2019, 3, 4, 5, 6, 7, NA))
    )
  }
})
