test_that("parttime works when used in the context of a dplyr::mutate", {
  skip_if_not_installed("dplyr")
  x <- c("2001", "1984", "3030-01-02", NA)

  expect_equal(
    dplyr::pull(dplyr::mutate(dplyr::tibble(x = x), y = as.parttime(x)), y),
    dplyr::pull(dplyr::tibble(x = x, y = as.parttime(x)), y)
  )
})
