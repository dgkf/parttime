withr::local_options(parttime.assume_tz_offset = 0)

plain_timespan <- function(x) crayon::strip_style(format(x, quote = FALSE))

# the `inclusive` column of a timespan as a matrix of start and end
inclusive_of <- function(x) {
  unname(vctrs::field(x, "tmspn_arr")[, "inclusive", , drop = TRUE] == 1)
}

test_that("timespan() reads a matrix `inclusive` with one row for each timespan", {
  start <- c("2019", "2020", "2021")
  end <- c("2020", "2021", "2022")
  inclusive <- rbind(c(TRUE, FALSE), c(FALSE, TRUE), c(TRUE, TRUE))

  x <- timespan(start, end, inclusive = inclusive)
  expect_identical(inclusive_of(x), inclusive)
  expect_identical(
    plain_timespan(x),
    c("[2019 \u2014 2020)", "(2020 \u2014 2021]", "[2021 \u2014 2022]")
  )

  # as many timespans as columns, where reading by column gives another answer
  x <- timespan(start[1:2], end[1:2], inclusive = rbind(c(TRUE, FALSE), c(TRUE, FALSE)))
  expect_identical(plain_timespan(x), c("[2019 \u2014 2020)", "[2020 \u2014 2021)"))
  x <- timespan(start[1:2], end[1:2], inclusive = rbind(c(TRUE, TRUE), c(FALSE, FALSE)))
  expect_identical(plain_timespan(x), c("[2019 \u2014 2020]", "(2020 \u2014 2021)"))
})

test_that("timespan() uses two values or one row of `inclusive` for every timespan", {
  start <- c("2019", "2020", "2021")
  end <- c("2020", "2021", "2022")
  cases <- rbind(
    data.frame(start = TRUE, end = FALSE, open = "[", close = ")"),
    data.frame(start = TRUE, end = TRUE, open = "[", close = "]"),
    data.frame(start = FALSE, end = TRUE, open = "(", close = "]"),
    data.frame(start = FALSE, end = FALSE, open = "(", close = ")")
  )
  for (i in seq_len(nrow(cases))) {
    expected <- paste0(cases$open[i], start, " \u2014 ", end, cases$close[i])
    as_vector <- c(cases$start[i], cases$end[i])
    expect_identical(plain_timespan(timespan(start, end, inclusive = as_vector)), expected)
    expect_identical(
      plain_timespan(timespan(start, end, inclusive = matrix(as_vector, nrow = 1))),
      expected
    )
    # one timespan
    expect_identical(
      plain_timespan(timespan(start[1], end[1], inclusive = as_vector)),
      expected[1]
    )
  }
  expect_identical(plain_timespan(timespan(start, end)), paste0("[", start, " \u2014 ", end, ")"))
})

test_that("timespan() recycles a start or an end against a matrix `inclusive`", {
  x <- timespan("2019", c("2020", "2021"), inclusive = cbind(c(TRUE, FALSE), TRUE))
  expect_identical(plain_timespan(x), c("[2019 \u2014 2020]", "(2019 \u2014 2021]"))
})

test_that("timespan() of no elements is empty for every shape of `inclusive`", {
  empty <- list(
    timespan(character(0), character(0)),
    timespan(character(0), character(0), inclusive = matrix(logical(0), nrow = 0, ncol = 2)),
    timespan(character(0), character(0), inclusive = cbind(TRUE, TRUE))
  )
  for (x in empty) {
    expect_s3_class(x, "timespan")
    expect_length(x, 0)
    expect_identical(plain_timespan(x), character(0))
  }
})

test_that("timespan() refuses an `inclusive` of the wrong shape or type", {
  start <- c("2019", "2020")
  end <- c("2020", "2021")
  cases <- list(
    list(inclusive = TRUE, regexp = "It is a vector of length 1\\."),
    list(inclusive = logical(0), regexp = "It is a vector of length 0\\."),
    list(inclusive = c(TRUE, FALSE, TRUE, FALSE), regexp = "It is a vector of length 4\\."),
    list(inclusive = matrix(TRUE, nrow = 3, ncol = 2), regexp = "It has 3 rows and 2 columns\\."),
    list(inclusive = matrix(TRUE, nrow = 2, ncol = 3), regexp = "It has 2 rows and 3 columns\\."),
    list(inclusive = matrix(TRUE, nrow = 2, ncol = 1), regexp = "It has 2 rows and 1 columns\\."),
    list(inclusive = array(TRUE, c(1, 2, 1)), regexp = "It is an array of 3 dimensions\\."),
    list(inclusive = c(1, 0), regexp = "must be `TRUE` or `FALSE`, with no missing value"),
    list(inclusive = c("TRUE", "FALSE"), regexp = "must be `TRUE` or `FALSE`, with no missing value"),
    list(inclusive = c(TRUE, NA), regexp = "must be `TRUE` or `FALSE`, with no missing value"),
    list(inclusive = cbind(c(TRUE, NA), TRUE), regexp = "must be `TRUE` or `FALSE`, with no missing value"),
    list(inclusive = NULL, regexp = "must be `TRUE` or `FALSE`, with no missing value")
  )
  for (case in cases) {
    expect_error(timespan(start, end, inclusive = case$inclusive), case$regexp)
  }
})

test_that("timespan() refuses an end that is definitely before its start", {
  cases <- rbind(
    data.frame(start = "2020", end = "2019"),
    data.frame(start = "2019-03", end = "2019-02"),
    data.frame(start = "2019-03-04", end = "2019-02"),
    data.frame(start = "2019-01-01T10:00:01", end = "2019-01-01T10:00:00"),
    # 11:00 at five hours ahead of UTC is 06:00 UTC, before 10:00 UTC
    data.frame(start = "2019-01-01T10:00Z", end = "2019-01-01T11:00+05:00")
  )
  for (i in seq_len(nrow(cases))) {
    expect_error(
      timespan(cases$start[i], cases$end[i]),
      "`end` is before `start` in 1 of 1 timespans. The first is element 1",
      fixed = TRUE,
      info = paste(cases$start[i], cases$end[i])
    )
    # whether either end is included does not make the order right
    expect_error(
      timespan(cases$start[i], cases$end[i], inclusive = c(TRUE, TRUE)),
      "`end` is before `start`",
      fixed = TRUE
    )
  }
})

test_that("timespan() names the first timespan that runs backwards", {
  expect_error(
    timespan(c("2019", "2020", "2021", "2022"), c("2020", "2019", "2022", "2020-06")),
    paste0(
      "`end` is before `start` in 2 of 4 timespans. ",
      "The first is element 2, from \"2020\" to \"2019\"."
    ),
    fixed = TRUE
  )
  # a start recycled against several ends
  expect_error(
    timespan("2019", c("2020", "2018")),
    "in 1 of 2 timespans. The first is element 2, from \"2019\" to \"2018\".",
    fixed = TRUE
  )
  # each value is written with the offset that explains the order
  expect_error(
    timespan("2019-01-01T10:00Z", "2019-01-01T11:00+05:00"),
    "from \"2019-01-01 10:00\" to \"2019-01-01 11:00+05:00\".",
    fixed = TRUE
  )
})

test_that("timespan() keeps an end that only may be before its start", {
  cases <- rbind(
    # a time in 2019 can be after one in June 2019
    data.frame(start = "2019-06", end = "2019", expected = "[2019-06 \u2014 2019)"),
    data.frame(start = "2019", end = "2019", expected = "[2019 \u2014 2019)"),
    data.frame(start = "2019", end = "2019-06", expected = "[2019 \u2014 2019-06)"),
    # a time in March 2019 can be after the fourth of that month
    data.frame(start = "2019-03-04", end = "2019-03", expected = "[2019-03-04 \u2014 2019-03)"),
    # the same time
    data.frame(
      start = "2019-01-01T10:00:00", end = "2019-01-01T10:00:00",
      expected = "[2019-01-01 10:00:00 \u2014 2019-01-01 10:00:00)"
    ),
    # 06:00 UTC is after 10:00 at five hours ahead of UTC, which is 05:00 UTC
    data.frame(
      start = "2019-01-01T10:00+05:00", end = "2019-01-01T06:00Z",
      expected = "[2019-01-01 10:00+05:00 \u2014 2019-01-01 06:00)"
    )
  )
  for (i in seq_len(nrow(cases))) {
    x <- timespan(cases$start[i], cases$end[i])
    expect_identical(plain_timespan(x), cases$expected[i])
  }
})

test_that("timespan() keeps a missing start or end", {
  expect_identical(is.na(timespan("2019", NA)), FALSE)
  expect_identical(is.na(timespan(NA, "2019")), FALSE)
  expect_identical(is.na(timespan(NA, NA)), TRUE)
  x <- timespan(c("2019", NA, "2021"), c(NA, "2019", "2022"))
  expect_length(x, 3)
  expect_identical(is.na(x), c(FALSE, FALSE, FALSE))
})

test_that("timespan() keeps an order that an unknown offset leaves open", {
  withr::local_options(parttime.assume_tz_offset = NA)
  # an hour apart, where the two offsets can differ by more
  expect_length(timespan("2019-01-01T11:00", "2019-01-01T10:00"), 1)
  # at -12:00 the first of January ends as the third begins at +14:00
  expect_length(timespan("2019-01-03", "2019-01-01"), 1)
  # no pair of offsets brings these together
  expect_error(timespan("2019-01-04", "2019-01-01"), "`end` is before `start`", fixed = TRUE)
  expect_error(timespan("2020", "2018"), "`end` is before `start`", fixed = TRUE)
})

test_that("a partial_time is cast to a timespan without the order check", {
  # the cast is what a comparison uses, so it must not compare in turn
  x <- as.parttime(c("2019", "2019-12-31T23:59:59", NA, "9999"))
  expect_identical(
    plain_timespan(as.timespan(x)),
    c(
      "[2019 \u2014 2020)",
      "[2019-12-31 23:59:59 \u2014 2019-12-31 23:59:59]",
      "NA",
      "[9999 \u2014 +10000)"
    )
  )
})

test_that("is.timespan() is deprecated in favour of is_timespan()", {
  span <- timespan("2019", "2020")
  expect_warning(out <- is.timespan(span), class = "parttime_deprecated")
  expect_identical(out, TRUE)
  expect_warning(out <- is.timespan(1), class = "deprecatedWarning")
  expect_identical(out, FALSE)
  # one warning a call
  expect_length(testthat::capture_warnings(is.timespan(span)), 1L)
  expect_silent(expect_identical(is_timespan(span), TRUE))
})
