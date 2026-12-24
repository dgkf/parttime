withr::local_options(parttime.assume_tz_offset = 0)

plain_timespan <- function(x) crayon::strip_style(format(x, quote = FALSE))

test_that("as.timespan() gives a missing timespan for a missing value of any type", {
  cases <- list(
    logical = NA,
    character = NA_character_,
    double = NA_real_,
    integer = NA_integer_,
    partial_time = as.parttime(NA)
  )
  for (nm in names(cases)) {
    x <- as.timespan(cases[[nm]])
    expect_s3_class(x, c("timespan", "vctrs_rcrd"), exact = FALSE)
    expect_identical(is.na(x), TRUE, info = nm)
    expect_identical(plain_timespan(x), "NA", info = nm)
  }

  x <- as.timespan(c(NA, NA, NA))
  expect_s3_class(x, "vctrs_rcrd")
  expect_identical(is.na(x), c(TRUE, TRUE, TRUE))
})

test_that("as.timespan() of no elements is an empty timespan", {
  cases <- list(
    character = character(0),
    logical = logical(0),
    partial_time = as.parttime(character(0)),
    null = NULL
  )
  for (nm in names(cases)) {
    x <- as.timespan(cases[[nm]])
    expect_s3_class(x, "vctrs_rcrd")
    expect_s3_class(x, "timespan")
    expect_length(x, 0)
    expect_identical(is.na(x), logical(0), info = nm)
  }
})

test_that("as.timespan() returns a timespan as it is", {
  x <- as.timespan(c("2019", NA, "2019-03-04T10:30:15"))
  expect_identical(as.timespan(x), x)
  expect_identical(as.timespan(x[0]), x[0])
  expect_identical(vctrs::vec_cast(x, x[0]), x)
})

test_that("as.timespan() reads text and a partial_time as the span of their times", {
  text <- c("2019", "2019-03", "2019-03-04", "2019-03-04T10:30", "2019-03-04T10:30:15", NA)
  expected <- c(
    "[2019 \u2014 2020)",
    "[2019-03 \u2014 2019-04)",
    "[2019-03-04 \u2014 2019-03-05)",
    "[2019-03-04 10:30 \u2014 2019-03-04 10:31)",
    "[2019-03-04 10:30:15 \u2014 2019-03-04 10:30:15]",
    "NA"
  )
  expect_identical(plain_timespan(as.timespan(text)), expected)
  expect_identical(plain_timespan(as.timespan(as.parttime(text))), expected)
  # one element at a time
  for (i in seq_along(text)) {
    expect_identical(plain_timespan(as.timespan(text[i])), expected[i])
    expect_identical(plain_timespan(as.timespan(as.parttime(text[i]))), expected[i])
  }
  # through vctrs, which is what combining and assignment use
  expect_identical(plain_timespan(vctrs::vec_cast(text, as.timespan("2000"))), expected)
  expect_identical(
    plain_timespan(vctrs::vec_cast(as.parttime(text), as.timespan("2000"))),
    expected
  )
})

# reads "<start>/<end>" by handing each half to the default parser
read_interval <- function(x, ...) {
  halves <- strsplit(x, "/", fixed = TRUE)
  timespan(
    vapply(halves, `[`, character(1), 1L),
    vapply(halves, `[`, character(1), 2L)
  )
}

# answers with one timespan however many values it is given
one_for_all <- function(x, ...) timespan("2019", "2020")

# reads a year into the array inside a timespan, a year long
read_year_array <- function(x, ...) {
  arr <- array(
    NA_real_,
    dim = c(length(x), 8L, 2L),
    dimnames = list(
      x,
      c("year", "month", "day", "hour", "min", "sec", "tzhour", "inclusive"),
      c("lb", "ub")
    )
  )
  arr[, "year", "lb"] <- as.numeric(x)
  arr[, "year", "ub"] <- as.numeric(x) + 1
  arr[, "tzhour", ] <- 0
  arr[, "inclusive", "lb"] <- 1
  arr[, "inclusive", "ub"] <- 0
  arr
}

test_that("as.timespan() reads text with the `format` function it is given", {
  x <- as.timespan(c("2019/2021", "2019-03/2019-06"), format = read_interval)
  expect_identical(
    plain_timespan(x),
    c("[2019 \u2014 2021)", "[2019-03 \u2014 2019-06)")
  )

  x <- as.timespan(c("1999", "2019"), format = read_year_array)
  expect_identical(plain_timespan(x), c("[1999 \u2014 2000)", "[2019 \u2014 2020)"))
  expect_identical(plain_timespan(as.timespan("1999", format = read_year_array)), "[1999 \u2014 2000)")

  # no element: `format` is not called, so one that cannot take none is no error
  expect_length(as.timespan(character(0), format = read_interval), 0)

  expect_error(
    as.timespan("2019", format = "(?<year>[0-9]{4})"),
    "`format` must be a function that reads text as timespans"
  )
})

test_that("as.timespan() refuses a value that is not a time", {
  refused <- list(
    TRUE,
    1,
    c(2019, NA),
    2019L,
    factor("2019"),
    list("2019"),
    list(NA),
    list(),
    matrix(1, nrow = 1, ncol = 8),
    array(1, dim = c(1, 8, 2))
  )
  for (x in refused) {
    expect_error(as.timespan(x), class = "vctrs_error_incompatible_type")
  }
  expect_error(as.timespan(1), "Can't convert `x` <double>")
})

test_that("an array is a timespan only with the dimensions and names of one", {
  arr <- vctrs::field(as.timespan(c("2019", "2019-03-04")), "tmspn_arr")
  expect_true(is_timespan_array(arr))
  expect_identical(
    plain_timespan(as.timespan(arr)),
    c("[2019 \u2014 2020)", "[2019-03-04 \u2014 2019-03-05)")
  )
  expect_true(is_timespan_array(arr[0, , , drop = FALSE]))
  expect_length(as.timespan(arr[0, , , drop = FALSE]), 0)

  swapped <- arr[, , c("ub", "lb"), drop = FALSE]
  reordered <- arr[, c("month", "year", "day", "hour", "min", "sec", "tzhour", "inclusive"), , drop = FALSE]
  unnamed <- unname(arr)
  for (bad in list(swapped, reordered, unnamed, arr[, , "lb"], arr[, -8, , drop = FALSE])) {
    expect_false(is_timespan_array(bad))
    expect_error(as.timespan(bad), class = "vctrs_error_incompatible_type")
  }
})

test_that("as.timespan() casts a Date to the whole of its day", {
  dates <- as.Date(c("2019-03-04", NA, "2020-02-29"))
  expected <- c("[2019-03-04 \u2014 2019-03-05)", "NA", "[2020-02-29 \u2014 2020-03-01)")

  x <- as.timespan(dates)
  expect_s3_class(x, "timespan")
  expect_identical(plain_timespan(x), expected)
  expect_identical(is.na(x), c(FALSE, TRUE, FALSE))
  expect_identical(x, as.timespan(as.parttime(dates)))
  expect_identical(plain_timespan(vctrs::vec_cast(dates, as.timespan("2000"))), expected)
  for (i in seq_along(dates)) {
    expect_identical(plain_timespan(as.timespan(dates[i])), expected[i])
  }

  expect_length(as.timespan(as.Date(character(0))), 0)
  expect_s3_class(as.timespan(as.Date(character(0))), "timespan")
})

test_that("as.timespan() casts a date-time to the one time it names", {
  cases <- rbind(
    data.frame(
      tz = "UTC",
      expected = "[2019-03-04 10:30:15 \u2014 2019-03-04 10:30:15]"
    ),
    # a zone at a fixed five hours behind UTC, whose POSIX name has the sign reversed
    data.frame(
      tz = "Etc/GMT+5",
      expected = "[2019-03-04 10:30:15-05:00 \u2014 2019-03-04 10:30:15-05:00]"
    )
  )
  for (i in seq_len(nrow(cases))) {
    ct <- as.POSIXct("2019-03-04 10:30:15", tz = cases$tz[i])
    expect_identical(plain_timespan(as.timespan(ct)), cases$expected[i])
    expect_identical(plain_timespan(as.timespan(as.POSIXlt(ct))), cases$expected[i])
    expect_identical(as.timespan(ct), as.timespan(as.parttime(ct)))
    # through vctrs, which finds a cast by the first class of its input
    expect_identical(
      plain_timespan(vctrs::vec_cast(ct, as.timespan("2000"))),
      cases$expected[i]
    )
    expect_identical(
      plain_timespan(vctrs::vec_cast(as.POSIXlt(ct), as.timespan("2000"))),
      cases$expected[i]
    )
  }

  ct <- as.POSIXct(c("2019-03-04 10:30:15", NA, "2019-03-04 10:30:15.25"), tz = "UTC")
  x <- as.timespan(ct)
  expect_identical(is.na(x), c(FALSE, TRUE, FALSE))
  expect_identical(
    plain_timespan(x),
    c(
      "[2019-03-04 10:30:15 \u2014 2019-03-04 10:30:15]",
      "NA",
      "[2019-03-04 10:30:15.250 \u2014 2019-03-04 10:30:15.250]"
    )
  )
  expect_length(as.timespan(ct[0]), 0)
})

test_that("as.timespan() passes the components never collected to the cast", {
  expect_identical(
    plain_timespan(as.timespan(as.Date(c("2019-03-01", "2019-03-04")), missing_day = c(TRUE, FALSE))),
    c("[2019-03 \u2014 2019-04)", "[2019-03-04 \u2014 2019-03-05)")
  )
  ct <- as.POSIXct("2019-03-04 00:00:00", tz = "UTC")
  expect_identical(
    plain_timespan(as.timespan(
      ct,
      missing_hour = TRUE, missing_minute = TRUE, missing_second = TRUE
    )),
    "[2019-03-04 \u2014 2019-03-05)"
  )
})

test_that("as.timespan() warns about text it cannot read, as as.parttime() does", {
  # the intervals of the SDTMIG, which the default parser does not read
  expect_warning(
    x <- as.timespan(cdisc_intervals),
    "Values could not be parsed (4 of 4 (100.0%))",
    fixed = TRUE
  )
  expect_identical(is.na(x), rep(TRUE, 4))

  text <- c("2019", "2003-12-15T10:00/2003-12-15T10:30", NA, "", "2019-03")
  expect_warning(
    x <- as.timespan(text),
    "Values could not be parsed (2 of 5 (40.0%))",
    fixed = TRUE
  )
  expect_identical(is.na(x), c(FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(
    plain_timespan(x),
    c("[2019 \u2014 2020)", "NA", "NA", "NA", "[2019-03 \u2014 2019-04)")
  )

  # the message names the text that failed, and is the one as.parttime() gives
  for_timespan <- tryCatch(as.timespan(text), warning = conditionMessage)
  for_parttime <- tryCatch(as.parttime(text), warning = conditionMessage)
  expect_identical(for_timespan, for_parttime)
  expect_match(for_timespan, "'2003-12-15T10:00/2003-12-15T10:30'", fixed = TRUE)

  # one element
  expect_warning(
    x <- as.timespan("sometime in 2019"),
    "Values could not be parsed (1 of 1 (100.0%))",
    fixed = TRUE
  )
  expect_identical(is.na(x), TRUE)
})

test_that("as.timespan() is silent when nothing fails to parse", {
  expect_silent(as.timespan(c("2019", NA, "2019-03-04T10:30:15")))
  expect_silent(as.timespan(NA_character_))
  expect_silent(as.timespan(character(0)))
  expect_silent(as.timespan("2019"))
})

test_that("as.timespan() reports unread text as `on.na` says", {
  text <- c("2019", "sometime in 2019")

  expect_error(as.timespan(text, on.na = "error"), "Values could not be parsed (1 of 2 (50.0%))", fixed = TRUE)
  expect_warning(as.timespan(text, on.na = "warning"), "Values could not be parsed")
  expect_warning(as.timespan(text, on.na = warning), "Values could not be parsed")
  expect_message(as.timespan(text, on.na = message), "Values could not be parsed")

  for (quiet in list("suppress", NULL, identity)) {
    expect_silent(x <- as.timespan(text, on.na = quiet))
    expect_identical(is.na(x), c(FALSE, TRUE))
  }

  # `on.na` is checked even when every value parses
  for (bad in list("bogus", 5, NA, TRUE, c("warning", "error"), character(0))) {
    expect_error(as.timespan("2019", on.na = bad), "Invalid argument passed to `on.na`")
    expect_error(as.timespan(text, on.na = bad), "Invalid argument passed to `on.na`")
  }
})

test_that("on_na_handler() gives the function that `on.na` names", {
  # the named ones are base warning() and stop(); report_na() signals in
  # their place, with a class and no call
  expect_identical(on_na_handler("warning"), warning)
  expect_identical(on_na_handler("error"), stop)
  expect_identical(on_na_handler("suppress"), identity)
  expect_identical(on_na_handler(NULL), identity)
  expect_identical(on_na_handler(message), message)
  expect_identical(on_na_handler(warning), warning)
  expect_identical(on_na_handler(stop), stop)
  for (bad in list("bogus", 5, NA, c("warning", "error"), character(0), list())) {
    cnd <- tryCatch(on_na_handler(bad), error = identity)
    expect_s3_class(cnd, "error")
    expect_match(conditionMessage(cnd), "Invalid argument passed to `on.na`", fixed = TRUE)
    expect_null(conditionCall(cnd))
  }
})

test_that("as.timespan() reports unread text without the internal call", {
  text <- c("2019", "sometime in 2019")
  expect_null(conditionCall(tryCatch(as.timespan(text, on.na = "error"), error = identity)))
  expect_null(conditionCall(tryCatch(as.timespan(text, on.na = "warning"), warning = identity)))
  expect_null(conditionCall(tryCatch(as.timespan(text, on.na = "bogus"), error = identity)))
})

test_that("as.parttime() still reports unread text as `on.na` says", {
  expect_warning(as.parttime("sometime"), "Values could not be parsed")
  expect_error(as.parttime("sometime", on.na = "error"), "Values could not be parsed")
  expect_silent(as.parttime("sometime", on.na = "suppress"))
  expect_silent(as.parttime("sometime", on.na = NULL))
  expect_error(as.parttime("sometime", on.na = "bogus"), "Invalid argument passed to `on.na`")
  expect_error(as.parttime("2019", on.na = 5), "Invalid argument passed to `on.na`")
})

test_that("as.timespan() refuses a `format` that loses or adds elements", {
  expect_error(
    as.timespan(c("2019", "2020"), format = one_for_all),
    "`format` returned 1 timespans for 2 values",
    fixed = TRUE
  )
})
