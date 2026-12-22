test_that("parttime works when used in the context of a dplyr::case_when", {
  skip_if_not_installed("dplyr")
  x <- as.parttime(c("2001", "1984", "3030-01-02", NA))

  expect_equal({
    dplyr::case_when(
      c(TRUE, FALSE, TRUE, FALSE) ~ x,
      FALSE ~ x,
      TRUE ~ x)
  }, {
    x
  })
})
