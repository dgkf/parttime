# Each conversion that reads a value as an instant, by name.  `as.numeric()` is
# here because it reaches `as.double()`.
instant_conversions <- list(
  as.POSIXct = function(x, ...) as.numeric(as.POSIXct(x, ...)),
  as.POSIXlt = function(x, ...) as.numeric(as.POSIXct(as.POSIXlt(x, ...))),
  as.double = function(x, ...) as.double(x, ...),
  as.numeric = function(x, ...) as.numeric(x, ...)
)

# Seconds from 1970-01-01 to 2019-03-04T00:00:00Z: 17959 days.
midnight_2019_03_04 <- 17959 * 86400

test_that("converting a partial value to an instant warns and reads a missing time as zero", {
  withr::local_options(parttime.assume_tz_offset = 0)
  cases <- rbind(
    data.frame(text = "2019-03-04", missing = "\"hour\", \"min\" and \"sec\"", seconds = 0),
    data.frame(text = "2019-03-04T10", missing = "\"min\" and \"sec\"", seconds = 10 * 3600),
    data.frame(text = "2019-03-04T10:30", missing = "\"sec\"", seconds = 10 * 3600 + 30 * 60)
  )
  for (name in names(instant_conversions)) {
    for (i in seq_len(nrow(cases))) {
      x <- as.parttime(cases$text[i])
      warned <- one_line(capture_warnings(out <- instant_conversions[[name]](x)))
      expect_identical(
        warned,
        paste0(
          "Converting a partial_time that is missing ", cases$missing[i],
          " (1 of 1 values). A missing hour, minute or second is read as zero, ",
          "and a value with no year, month, day or UTC offset converts to NA. ",
          "To choose the missing values, and to avoid this warning, use ",
          "`impute_time()` before converting."
        ),
        info = paste(name, cases$text[i])
      )
      expect_identical(
        out, midnight_2019_03_04 + cases$seconds[i],
        info = paste(name, cases$text[i])
      )
    }
  }
})

test_that("a value with no year, month or day warns and has no instant", {
  withr::local_options(parttime.assume_tz_offset = 0)
  cases <- rbind(
    data.frame(text = "2019", missing = "\"month\", \"day\", \"hour\", \"min\" and \"sec\""),
    data.frame(text = "2019-03", missing = "\"day\", \"hour\", \"min\" and \"sec\""),
    data.frame(text = "--03-04T10:30:15", missing = "\"year\""),
    data.frame(text = "2019---04T10:30:15", missing = "\"month\""),
    data.frame(text = "2019-03--T10:30:15", missing = "\"day\"")
  )
  no_date <- suppressWarnings(as.parttime(cases$text, format = parse_cdisc_datetime))
  for (name in names(instant_conversions)) {
    for (i in seq_along(no_date)) {
      warned <- one_line(capture_warnings(out <- instant_conversions[[name]](no_date[i])))
      expect_length(warned, 1L)
      expect_match(
        warned,
        paste0("missing ", cases$missing[i], " (1 of 1 values)"),
        fixed = TRUE,
        info = paste(name, cases$text[i])
      )
      expect_identical(out, NA_real_, info = paste(name, cases$text[i]))
    }
  }
  # `as.Date()` reads the date of the instant, and there is none
  for (i in seq_along(no_date)) {
    warned <- one_line(capture_warnings(out <- as.Date(no_date[i])))
    expect_length(warned, 1L)
    expect_match(warned, "Converting a partial_time that is missing", fixed = TRUE)
    expect_identical(out, as.Date(NA))
  }
})

test_that("a complete value converts without a warning", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2019-03-04T10:30:15", "2019-03-04T10:30:15+05:30", NA))
  expected <- midnight_2019_03_04 + c(10.5 * 3600 + 15, 5 * 3600 + 15, NA)
  for (name in names(instant_conversions)) {
    expect_silent(out <- instant_conversions[[name]](x))
    expect_identical(out, expected, info = name)
  }
  expect_silent(out <- as.Date(x))
  expect_identical(out, as.Date(c("2019-03-04", "2019-03-04", NA)))
})

test_that("as.Date() does not warn for a missing time of day", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2019-03-04", "2019-03-04T10", "2019-03-04T10:30"))
  expect_silent(out <- as.Date(x))
  expect_identical(out, rep(as.Date("2019-03-04"), 3))
})

test_that("a value with no UTC offset warns and has no instant", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c("2019-03-04T10:30:15", "2019-03-04T10:30:15Z"))
  for (name in names(instant_conversions)) {
    warned <- one_line(capture_warnings(out <- instant_conversions[[name]](x)))
    expect_length(warned, 1L)
    expect_match(warned, "missing \"tzhour\" (1 of 2 values)", fixed = TRUE, info = name)
    expect_identical(out, midnight_2019_03_04 + c(NA, 10.5 * 3600 + 15), info = name)
  }
  # a date alone names a date, not an instant, so `as.Date()` gives it
  # without an offset; a time with no offset still has no date to give
  warned <- one_line(capture_warnings(
    out <- as.Date(as.parttime(c("2019-03-04", "2019-03-04T10:30:15", "2019-03-04T10:30:15Z")))
  ))
  expect_length(warned, 1L)
  expect_match(warned, "missing \"tzhour\" (1 of 3 values)", fixed = TRUE)
  expect_identical(out, as.Date(c("2019-03-04", NA, "2019-03-04")))
})

test_that("as.Date() of a date with no time of day gives the date written", {
  x <- parttime(
    year = c(2019, 2019, -44, 2019), month = 3, day = c(4, 4, 15, 4),
    hour = c(NA, NA, NA, 0), tzhour = c(5.5, -12, 14, 5.5)
  )
  expect_silent(out <- as.Date(x, tz = "UTC"))
  # with a time of day the date is that of the instant: 2019-03-03T18:30Z
  expect_identical(
    out,
    c(
      as.Date("2019-03-04"), as.Date("2019-03-04"),
      lubridate::make_date(-44, 3, 15), as.Date("2019-03-03")
    )
  )
})

test_that("the warning counts the partial values and names each missing field once", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2019", "2019-03-04T10:30:15", NA, "2019-03-04T10", "2019-03"))
  warned <- one_line(capture_warnings(as.POSIXct(x)))
  expect_length(warned, 1L)
  expect_match(
    warned,
    "missing \"month\", \"day\", \"hour\", \"min\" and \"sec\" (3 of 5 values)",
    fixed = TRUE
  )
  # the call is the conversion's, so the message says which conversion warned
  cnd <- tryCatch(as.POSIXct(x), warning = identity)
  expect_s3_class(cnd, "warning")
  expect_identical(as.character(conditionCall(cnd))[1], "as.POSIXct.partial_time")
})

test_that("`warn = FALSE` converts without the warning", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2019", "2019-03-04"))
  for (name in names(instant_conversions)) {
    expect_silent(out <- instant_conversions[[name]](x, warn = FALSE))
    expect_identical(out, c(NA, midnight_2019_03_04), info = name)
  }
  expect_silent(out <- as.Date(x, warn = FALSE))
  expect_identical(out, as.Date(c(NA, "2019-03-04")))
})

test_that("missing, empty and single values convert without a warning", {
  withr::local_options(parttime.assume_tz_offset = 0)
  for (name in names(instant_conversions)) {
    expect_silent(out <- instant_conversions[[name]](as.parttime(NA)))
    expect_identical(out, NA_real_, info = name)
    expect_silent(out <- instant_conversions[[name]](as.parttime(character(0))))
    expect_identical(out, numeric(0), info = name)
    expect_silent(out <- instant_conversions[[name]](as.parttime("2019-03-04T00:00:00")))
    expect_identical(out, midnight_2019_03_04, info = name)
  }
  expect_silent(out <- as.Date(as.parttime(NA)))
  expect_identical(out, as.Date(NA))
  expect_silent(out <- as.Date(as.parttime(character(0))))
  expect_identical(out, as.Date(character(0)))
})

test_that("a POSIXct converts to a partial time and back to the same instant", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # zones on the hour, off the hour and either side of a daylight saving change
  for (zone in c("UTC", "America/New_York", "Asia/Kolkata", "Asia/Kathmandu")) {
    ct <- as.POSIXct(
      c("2001-01-15 10:30:15", "2001-06-15 23:59:59", "2024-03-10 00:00:00"),
      tz = zone
    )
    expect_silent(back <- as.POSIXct(as.parttime(ct)))
    expect_identical(as.numeric(back), as.numeric(ct), info = zone)
  }
})

test_that("a complete partial time converts to POSIXct and back to the same UTC fields", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c(
    "2019-03-04T10:30:15", "2019-03-04T23:30:00-05:00", "2019-03-04T02:00:00+05:30",
    "2019-12-31T23:59:59-12:00", "2019-03-04T10:30:15.25"
  ))
  expect_silent(back <- as.parttime(as.POSIXct(x)))
  expect_equal(fields_of(back), fields_of(to_gmt(x)), tolerance = 1e-9)
  # a value already in UTC comes back as it was
  expect_identical(fields_of(back[1]), fields_of(x[1]))
})
