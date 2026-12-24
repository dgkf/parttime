ymdhms <- function(x) unname(vctrs::field(x, "pttm_mat")[, 1:6, drop = FALSE])

test_that("mid is the time nearest the middle of the timespan", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2019", "2019-02", "2020-02", "2019-04", "2019-03-04", "2019-03-04T10", "2019-03-04T10:30", NA))
  expect_identical(
    ymdhms(impute_time_mid(x)),
    rbind(
      c(2019, 7, 2, 12, 0, 0), c(2019, 2, 15, 0, 0, 0), c(2020, 2, 15, 12, 0, 0),
      c(2019, 4, 16, 0, 0, 0), c(2019, 3, 4, 12, 0, 0), c(2019, 3, 4, 10, 30, 0),
      c(2019, 3, 4, 10, 30, 30), rep(NA, 6)
    )
  )
  expect_identical(ymdhms(impute_date_mid(x[1:2])), rbind(c(2019, 7, 2, NA, NA, NA), c(2019, 2, 15, NA, NA, NA)))
  # a known field after an unknown one is kept
  expect_identical(ymdhms(impute_time_mid(parttime(2019, 3, 1, 10, NA, 15))), rbind(c(2019, 3, 1, 10, 29, 15)))
  expect_identical(ymdhms(impute_time_mid(parttime(2019, NA, 31))), rbind(c(2019, 7, 31, 0, 0, 0)))
})

test_that("mid of an unknown year is taken within the year 0000", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(ymdhms(with_placeholder_year(impute_time_mid(parttime(NA, 3)))), rbind(c(0, 3, 16, 12, 0, 0)))
  expect_identical(ymdhms(with_placeholder_year(impute_time_mid(parttime(NA, 2, 29)))), rbind(c(0, 2, 29, 12, 0, 0)))
})

test_that("ties go to the earlier time", {
  known <- c(year = 2019, month = 3, day = 4, hour = NA, min = 0, sec = 0)
  target <- c(year = 2019, month = 3, day = 4, hour = 11, min = 30, sec = 0)
  expect_identical(unname(nearest_to(known, target, NULL, NULL)), c(2019, 3, 4, 11, 0, 0))
  target[["sec"]] <- 0.5
  expect_identical(unname(nearest_to(known, target, NULL, NULL)), c(2019, 3, 4, 12, 0, 0))
})

test_that("bounds move the middle into them where the value allows", {
  withr::local_options(parttime.assume_tz_offset = 0)
  y <- as.parttime("2019")
  expect_identical(ymdhms(impute_time_mid(y, not_before = as.Date("2019-09-01"))), rbind(c(2019, 9, 1, 0, 0, 0)))
  expect_identical(ymdhms(impute_time_mid(y, not_after = as.Date("2019-03-01"))), rbind(c(2019, 3, 1, 23, 59, 59)))
  # the middle already within the bounds is kept
  expect_identical(
    ymdhms(impute_time_mid(y, not_before = as.Date("2019-03-01"), not_after = as.Date("2019-09-01"))),
    rbind(c(2019, 7, 2, 12, 0, 0))
  )
  # bounds outside the value are set aside
  expect_identical(ymdhms(impute_time_mid(y, not_before = as.Date("2021-03-01"))), rbind(c(2019, 7, 2, 12, 0, 0)))
  # a bound gives an unknown year, and the middle is taken in that year
  expect_identical(ymdhms(impute_time_mid(parttime(NA, 3, 1), not_before = as.Date("2020-02-10"))), rbind(c(2020, 3, 1, 12, 0, 0)))
  # the nearest time the known fields allow within the bounds
  expect_identical(
    ymdhms(impute_time_mid(parttime(2019, NA, 31), not_before = as.Date("2019-08-15"))),
    rbind(c(2019, 8, 31, 0, 0, 0))
  )
})

test_that("the middle of an unknown year is taken in the year a bound supplies", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_no_warning(out <- impute_time_mid(parttime(NA, 3), not_before = as.Date("2020-02-10")))
  expect_identical(ymdhms(out), rbind(c(2020, 3, 16, 12, 0, 0)))
  # the latest March 1st not after 10 February 2020 is in 2019
  expect_no_warning(out <- impute_time_mid(parttime(NA, 3, 1), not_after = as.Date("2020-02-10")))
  expect_identical(ymdhms(out), rbind(c(2019, 3, 1, 12, 0, 0)))
  expect_no_warning(out <- impute_time_mid(parttime(NA, 3), not_after = as.Date("2020-03-10")))
  expect_identical(ymdhms(out), rbind(c(2020, 3, 10, 23, 59, 59)))
  # both bounds: the year of the earliest time not before not_before
  expect_identical(
    ymdhms(impute_time_mid(parttime(NA, 3), not_before = as.Date("2020-02-10"), not_after = as.Date("2021-12-31"))),
    rbind(c(2020, 3, 16, 12, 0, 0))
  )
})

test_that("not_before later than not_after is an error", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_error(
    impute_time_mid(parttime(2019), not_before = as.Date("2019-10-01"), not_after = as.Date("2018-01-01")),
    "`not_before` is later than `not_after` for 1 value, the first element 1",
    class = "parttime_invalid_argument"
  )
  expect_error(
    impute_time_mid(parttime(c(2019, 2019, NA)), not_before = as.Date(c("2019-01-01", "2019-10-01", "2019-10-01")),
                    not_after = as.Date("2019-03-01")),
    "for 2 values, the first element 2", class = "parttime_invalid_argument"
  )
  # compared as instants: 10:00 at +02:00 is before 09:00 UTC
  expect_no_error(impute_time_mid(
    parttime(2019, 3, 1, tzhour = 0),
    not_before = parttime(2019, 3, 1, 10, 0, 0, tzhour = 2),
    not_after = parttime(2019, 3, 1, 9, 0, 0, tzhour = 0)
  ))
  # equal bounds are allowed
  expect_identical(
    ymdhms(impute_time_mid(parttime(2019), not_before = as.Date("2019-03-01"), not_after = as.POSIXct("2019-03-01", tz = "UTC"))),
    rbind(c(2019, 3, 1, 0, 0, 0))
  )
})

test_that("a bound the value cannot meet alone is set aside, and the other kept", {
  withr::local_options(parttime.assume_tz_offset = 0)
  # not_after before 2019 cannot be met; not_before can
  expect_identical(
    ymdhms(impute_time_mid(parttime(2019), not_before = as.Date("2019-10-01"), not_after = as.Date("2020-01-01"))),
    rbind(c(2019, 10, 1, 0, 0, 0))
  )
  expect_identical(
    ymdhms(impute_time_mid(parttime(2019), not_before = as.Date("2017-10-01"), not_after = as.Date("2018-01-01"))),
    rbind(c(2019, 7, 2, 12, 0, 0))
  )
  expect_identical(
    ymdhms(impute_time_mid(parttime(2019), not_before = as.Date("2020-10-01"), not_after = as.Date("2021-01-01"))),
    rbind(c(2019, 7, 2, 12, 0, 0))
  )
  expect_identical(
    ymdhms(impute_time_mid(parttime(2019), not_before = as.Date("2018-10-01"), not_after = as.Date("2019-03-01"))),
    rbind(c(2019, 3, 1, 23, 59, 59))
  )
  # with a field unknown before a known one: bounds after 2019, which no 7th of
  # 2019 meets, are set aside; then a not_before in 2018 that every 7th meets,
  # and a not_after of 31 January, whose latest 7th is the end of 7 January
  expect_identical(
    ymdhms(impute_time_mid(as.parttime("2019---07", format = parse_cdisc_datetime),
                           not_before = as.Date("2020-01-01"), not_after = as.Date("2021-01-31"))),
    rbind(c(2019, 7, 7, 0, 0, 0))
  )
  expect_identical(
    ymdhms(impute_time_mid(as.parttime("2019---07", format = parse_cdisc_datetime),
                           not_before = as.Date("2018-01-01"), not_after = as.Date("2019-01-31"))),
    rbind(c(2019, 1, 7, 23, 59, 59))
  )
})

test_that("bounds each met alone but not together are both set aside", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime("2019---07", format = parse_cdisc_datetime)
  # no 7th lies between 10 and 20 May
  expect_identical(
    ymdhms(impute_time_mid(x, not_before = as.Date("2019-05-10"), not_after = as.Date("2019-05-20"))),
    ymdhms(impute_time_mid(x))
  )
  # an unknown year: no 1 March lies between 10 and 20 February 2020
  y <- parttime(NA, 3, 1)
  expect_warning(
    out <- impute_time_mid(y, not_before = as.Date("2020-02-10"), not_after = as.Date("2020-02-20")),
    class = "parttime_impute_unknown_year"
  )
  expect_identical(ymdhms(out), rbind(c(0, 3, 1, 12, 0, 0)))
})

test_that("an unknown field before a known one keeps a bound it can meet", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime("2019---07", format = parse_cdisc_datetime)
  # the middle, in July, comes down to not_after, and the latest 7th before it
  # is the last second of 7 May
  expect_identical(
    ymdhms(impute_time_mid(x, not_before = as.Date("2019-05-01"), not_after = as.Date("2019-05-20"))),
    rbind(c(2019, 5, 7, 23, 59, 59))
  )
})
