withr::local_options(parttime.assume_tz_offset = NULL)

test_that("wrap_vec() handles strings wider than the available width", {
  long <- strrep("x", 80)
  expect_warning(
    res <- as.parttime(c("bad", long)),
    "Values could not be parsed"
  )
  expect_identical(is.na(res), c(TRUE, TRUE))

  withr::local_options(width = 40L)
  expect_warning(
    res_narrow <- as.parttime(c("bad", strrep("y", 35))),
    "Values could not be parsed"
  )
  expect_identical(is.na(res_narrow), c(TRUE, TRUE))

  expect_identical(
    wrap_vec(c("bad", long), indent = 4L, width = 76L),
    paste0("    bad", strrep(" ", 79), "\n    ", long, "  ")
  )
})

test_that("offset_minutes() rounds fractional hour offsets to whole minutes", {
  expect_identical(offset_minutes(c(0, 5 + 10 / 60, -(5 + 1 / 60), NA_real_)), c(0, 310, -301, NA_real_))
})
