plain <- function(x, ...) crayon::strip_style(format(x, ..., quote = FALSE))

seconds_cases <- function() {
  parttime(
    year = 2015, month = c(4, 4, 4, 4, 12), day = c(13, 13, 13, 13, 31),
    hour = c(10, 10, 10, 10, 23), min = c(30, 30, 30, 30, 59),
    sec = c(59.9995, 59.9999, 0.9996, 12.25, 59.9999),
    tzhour = 0
  )
}

test_that("format() rounds the seconds as a whole and carries a minute", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- seconds_cases()
    # 59.9995 is held as a little less than that, so it rounds down
    expected <- c(
      "2015-04-13 10:30:59.999",
      "2015-04-13 10:31:00",
      "2015-04-13 10:30:01",
      "2015-04-13 10:30:12.250",
      "2016-01-01 00:00:00"
    )
    expect_equal(plain(x), expected)
    for (i in seq_along(x)) {
      expect_equal(plain(x[i]), expected[i])
    }
  })
})

test_that("as.character() rounds the seconds as a whole and carries a minute", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(
      as.character(seconds_cases()),
      c("2015-04-13 10:30:59.999 +0000",
        "2015-04-13 10:31:00.000 +0000",
        "2015-04-13 10:30:01.000 +0000",
        "2015-04-13 10:30:12.250 +0000",
        "2016-01-01 00:00:00.000 +0000")
    )
  })
})

test_that("format(), as.character() and as.POSIXlt() give the same time", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- seconds_cases()
    lt <- format(as.POSIXlt(x, warn = FALSE), "%Y-%m-%d %H:%M:%OS3")
    expect_equal(
      lt,
      c("2015-04-13 10:30:59.999", "2015-04-13 10:31:00.000",
        "2015-04-13 10:30:01.000", "2015-04-13 10:30:12.250",
        "2016-01-01 00:00:00.000")
    )
    expect_equal(sub(" \\+0000$", "", as.character(x)), lt)
    expect_equal(plain(x, verbose = TRUE), sub("\\.000$", "", lt))
  })
})

test_that("a second that rounds to 60 beneath an unknown minute keeps it unknown", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- parttime(2015, 4, 13, 10, NA, 59.9999, tzhour = 0)
    expect_equal(plain(x), "2015-04-13 10:??:00")
    expect_equal(as.character(x), "2015-04-13 10:00.000 +0000")
  })
})

test_that("format() of a missing second, a missing value and no values", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- parttime(2015, 4, 13, 10, 30, c(NA, 59.9999), tzhour = 0)
    expect_equal(plain(x), c("2015-04-13 10:30", "2015-04-13 10:31:00"))
    x <- c(as.parttime(NA_character_), parttime(2015, 4, 13, 10, 30, 59.9999, tzhour = 0))
    expect_equal(plain(x), c("NA", "2015-04-13 10:31:00"))
    expect_equal(plain(as.parttime(character(0))), character(0))
  })
})
