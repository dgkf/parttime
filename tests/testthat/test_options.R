assume <- function(opt, code) {
  withr::with_options(list(parttime.assume_tz_offset = opt), code)
}

test_that("an unset option assumes UTC", {
  expect_identical(assume(NULL, assumed_tz_offset()), 0)

  # every way of making a value takes the same default
  made <- assume(NULL, list(
    text = as.parttime("2019-07-01T10:00:00"),
    fields = parttime(2019, 7, 1, 10, 0, 0),
    date = as.parttime(as.Date("2019-07-01"))
  ))
  expect_equal(unname(tz(made$text)), 0)
  expect_equal(unname(tz(made$fields)), 0)
  expect_equal(unname(tz(made$date)), 0)

  # so the value names an instant, the same one wherever the script runs
  expect_equal(
    as.POSIXct(made$text, tz = "UTC"),
    as.POSIXct("2019-07-01 10:00:00", tz = "UTC"),
    ignore_attr = "names"
  )
})

test_that("an unset option gives the same values as an option of zero", {
  txt <- c("2019", "2019-03", "2019-07-01T10:00:00", "2019-07-01T10:00:00+02:00", NA)
  expect_identical(
    assume(NULL, as.parttime(txt)),
    assume(0, as.parttime(txt))
  )
  expect_identical(
    assume(NULL, format(as.parttime(txt))),
    assume(0, format(as.parttime(txt)))
  )
})

test_that("making a value leaves the option unset", {
  assume(NULL, {
    as.parttime("2019-07-01T10:00:00")
    parttime(2019)
    expect_null(getOption("parttime.assume_tz_offset"))
  })
})

test_that("loading the package sets no option and prints nothing", {
  # A new R process would load the installed package, which is the one under
  # test only when the tests run from an installed copy, as in R CMD check.
  skip_if(
    exists(".__DEVTOOLS__", envir = asNamespace("parttime"), inherits = FALSE),
    "the package is loaded from source, not installed"
  )
  script <- withr::local_tempfile(fileext = ".R")
  writeLines(
    c(
      "invisible(loadNamespace('parttime'))",
      "cat('option unset:', is.null(getOption('parttime.assume_tz_offset')))"
    ),
    script
  )
  out <- system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script)),
    stdout = TRUE, stderr = TRUE
  )
  expect_equal(out, "option unset: TRUE")
})

test_that("UTC may be named", {
  expect_identical(assume("UTC", assumed_tz_offset()), 0)
  expect_identical(assume("GMT", assumed_tz_offset()), 0)
  expect_identical(assume("Z", assumed_tz_offset()), 0)
  expect_identical(assume(0L, assumed_tz_offset()), 0)
  expect_identical(assume("+0000", assumed_tz_offset()), 0)
  expect_identical(assume("-000", assumed_tz_offset()), 0)
})

test_that("a fixed offset is read in minutes or as text", {
  expect_identical(assume(-240, assumed_tz_offset()), -240)
  expect_identical(assume(330L, assumed_tz_offset()), 330)
  expect_identical(assume(90.5, assumed_tz_offset()), 90.5)
  expect_identical(assume("+0530", assumed_tz_offset()), 330)
  expect_identical(assume("-0400", assumed_tz_offset()), -240)
  expect_identical(assume("0530", assumed_tz_offset()), 330)
  expect_identical(assume("+530", assumed_tz_offset()), 330)
  expect_identical(assume("+1400", assumed_tz_offset()), 840)
  expect_identical(assume("-1200", assumed_tz_offset()), -720)
  expect_identical(assume("+0059", assumed_tz_offset()), 59)
  expect_identical(assume("+05:30", assumed_tz_offset()), 330)
  expect_identical(assume("-05:30", assumed_tz_offset()), -330)
  expect_identical(assume("+14", assumed_tz_offset()), 840)
  expect_identical(assume("-04", assumed_tz_offset()), -240)

  # the size of the offset is the user's choice
  expect_identical(assume(900, assumed_tz_offset()), 900)
  expect_identical(assume("+2500", assumed_tz_offset()), 1500)

  expect_equal(unname(tz(assume("+0530", as.parttime("2019-07-01T10:00:00")))), 330)
  # an offset written in the text is kept
  expect_equal(unname(tz(assume("+0530", as.parttime("2019-07-01T10:00:00Z")))), 0)
})

test_that("NA assumes nothing", {
  expect_identical(assume(NA, assumed_tz_offset()), NA_real_)
  expect_identical(assume(NA_real_, assumed_tz_offset()), NA_real_)
  expect_identical(assume(NA_integer_, assumed_tz_offset()), NA_real_)
  expect_identical(assume(NA_character_, assumed_tz_offset()), NA_real_)
  expect_identical(assume(NaN, assumed_tz_offset()), NA_real_)

  x <- assume(NA, as.parttime("2019-07-01T10:00:00"))
  expect_equal(unname(tz(x)), NA_real_)
  expect_equal(
    as.POSIXct(x, tz = "UTC", warn = FALSE), as.POSIXct(NA, tz = "UTC"),
    ignore_attr = "names"
  )
})

test_that("text that is not UTC or an offset is refused", {
  # zones are not handled, so a zone name is refused and not looked up
  not_offsets <- c(
    "America/New_York", "Europe/London", "local", "z", "utc", "UTC ",
    "", "0", "-0", "5", "14", "+5", "05:30", " +0530", "+0560", "+05:60",
    "+0199", "+05300"
  )
  for (txt in not_offsets) {
    expect_error(
      assume(txt, assumed_tz_offset()),
      paste0(
        "The option `parttime.assume_tz_offset` is \"", txt, "\", which is not ",
        "\"UTC\", \"GMT\", \"Z\" or a \"+HHMM\", \"+HH:MM\" or \"+HH\" offset. ",
        "A time zone name is supported only by the `tz` of the imputation functions"
      ),
      fixed = TRUE,
      info = txt
    )
  }
  # the error reaches the user from the functions that make a value
  expect_error(
    assume("America/New_York", as.parttime("2019-07-01T10:00:00")),
    "A time zone name is supported only by the `tz` of the imputation functions"
  )
  expect_error(
    assume("America/New_York", parttime(2019)),
    "A time zone name is supported only by the `tz` of the imputation functions"
  )
  expect_error(
    assume("America/New_York", as.parttime(as.Date("2019-07-01"))),
    "A time zone name is supported only by the `tz` of the imputation functions"
  )
})

test_that("an option that is not one offset is refused", {
  not_one_offset <- list(
    c(0, 60), numeric(0), character(0), c("UTC", "GMT"), TRUE, list(0),
    factor("UTC"), as.Date("2019-07-01"), 1i
  )
  for (opt in not_one_offset) {
    expect_error(
      assume(opt, assumed_tz_offset()),
      "must be one number of minutes",
      info = deparse(opt)
    )
  }
  expect_error(assume(Inf, assumed_tz_offset()), "must be a finite number")
  expect_error(assume(-Inf, assumed_tz_offset()), "must be a finite number")
})

test_that("an explicit `tz` formats without reading the option", {
  x <- assume(0, as.parttime("2019-07-01T10:00:00+02:00"))
  expect_identical(
    assume("America/New_York", format(x, tz = TRUE, quote = FALSE)),
    assume(0, format(x, tz = TRUE, quote = FALSE))
  )
})
