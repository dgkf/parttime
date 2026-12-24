# A comparison prints and formats as the logical it holds, with uncertain
# results as NA
uncertain_comparison <- function() {
  as.parttime(c("2019", "2020", "2021")) < as.parttime("2020-06")
}

test_that("a partial_time_logical prints as its logical values", {
  x <- uncertain_comparison()
  expect_identical(capture.output(print(x)), capture.output(print(c(TRUE, NA, FALSE))))
  expect_identical(capture.output(out <- print(x)), "[1]  TRUE    NA FALSE")
  expect_identical(out, c(TRUE, NA, FALSE))
})

test_that("a partial_time_logical formats as its logical values", {
  expect_identical(format(uncertain_comparison()), c(" TRUE", "   NA", "FALSE"))
})
