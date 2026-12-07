test_that("as.interval() of a partial_time is the timespan it covers", {
  x <- as.parttime(c("2019", "2019-06-15", "2019-06-15T10:20:30", NA))
  span <- lubridate::as.interval(x)

  expect_s3_class(span, "timespan")
  expect_identical(span, as.timespan(x))
  expect_identical(is.na(span), c(FALSE, FALSE, FALSE, TRUE))

  # the year 2019 runs from its first instant to the first instant of 2020
  bounds <- vctrs::field(span, "tmspn_arr")
  expect_identical(unname(bounds[1, "year", ]), c(2019, 2020))
  expect_identical(unname(bounds[2, c("year", "month", "day"), 1]), c(2019, 6, 15))
  expect_identical(unname(bounds[2, c("year", "month", "day"), 2]), c(2019, 6, 16))
})

test_that("as.interval() of a timespan is that timespan", {
  span <- as.timespan(as.parttime(c("2019", "2019-06-15", NA)))
  expect_identical(lubridate::as.interval(span), span)
})

test_that("as.interval() keeps an empty vector empty and one element single", {
  empty <- lubridate::as.interval(as.parttime(character(0)))
  expect_s3_class(empty, "timespan")
  expect_identical(length(empty), 0L)
  expect_identical(length(lubridate::as.interval(as.timespan(as.parttime(character(0))))), 0L)

  expect_identical(length(lubridate::as.interval(as.parttime("2019"))), 1L)
})

test_that("lubridate's as.interval() still converts its own classes", {
  # the S4 generic is lubridate's, with the parttime methods added to it
  at <- as.POSIXct("2019-01-01", tz = "UTC")
  expect_s4_class(lubridate::as.interval(lubridate::days(1), at), "Interval")
})
