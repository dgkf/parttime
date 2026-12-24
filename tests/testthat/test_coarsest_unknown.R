test_that("coarsest_unknown() names the first field that is not known", {
  x <- c(
    as.parttime(c("2019", "2019-03", "2019-03-04", "2019-03-04T10",
                  "2019-03-04T10:30", "2019-03-04T10:30:15")),
    parttime(NA, 3, 4), parttime(2019, NA, 4, 10), as.parttime(NA)
  )
  expect_identical(
    coarsest_unknown(x),
    c("month", "day", "hour", "minute", "second", NA,
      "year", "month", NA)
  )
  # the offset is not one of the fields
  expect_identical(coarsest_unknown(parttime(2019, 3, 4, 10, 30, 15, tzhour = NA)), NA_character_)
  expect_identical(coarsest_unknown(as.parttime(character(0))), character(0))
})

test_that("coarsest_unknown() refuses a timespan and other types", {
  expect_error(coarsest_unknown(as.timespan("2019")), class = "parttime_timespan_unsupported")
  expect_error(coarsest_unknown("2019"), "must be a partial_time; it is character", class = "parttime_invalid_argument")
  expect_error(coarsest_unknown(as.Date("2019-01-01")), class = "parttime_invalid_argument")
})

test_that("the CDISC imputation flags follow from coarsest_unknown()", {
  x <- as.parttime(c("2019", "2019-03", "2019-03-04", "2019-03-04T10",
                     "2019-03-04T10:30", "2019-03-04T10:30:15"))
  level <- coarsest_unknown(x)
  dtf <- unname(c(year = "Y", month = "M", day = "D")[level])
  tmf <- unname(c(year = "H", month = "H", day = "H", hour = "H", minute = "M", second = "S")[level])
  expect_identical(dtf, c("M", "D", NA, NA, NA, NA))
  expect_identical(tmf, c("H", "H", "H", "M", "S", NA))
})
