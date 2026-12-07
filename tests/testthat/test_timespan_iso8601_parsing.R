test_that("parsing iso8601 week without weekday produces timespan", {
  expect_silent(tmspn <- as.timespan(iso8601_dates[[5]]))

  expect_equal(month(start(tmspn)), 3)
  expect_equal(day(start(tmspn)), 22)

  expect_equal(month(end(tmspn)), 3)
  expect_equal(day(end(tmspn)), 29)

  expect_silent(tmspn <- as.timespan("2022-W06"))

  expect_equal(day(start(tmspn)), 7)
  expect_equal(day(end(tmspn)), 14)
  expect_equal(day(end(tmspn)) - day(start(tmspn)), 7)
})
