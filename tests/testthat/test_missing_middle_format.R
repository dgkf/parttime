# Values with an unknown field before a known one are read, written and printed
# without a warning, and their text reads back as the same value.
middle <- c("2019---07", "--07-07", "2003-12-15T-:15", "2003-12-15T13:-:17")

test_that("a value with an unknown field before a known one is parsed silently", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_silent(x <- as.parttime(middle, format = parse_cdisc_datetime))
  expect_identical(
    unname(vctrs::field(x, "pttm_mat")),
    rbind(
      c(2019, NA, 7, NA, NA, NA, 0),
      c(NA, 7, 7, NA, NA, NA, 0),
      c(2003, 12, 15, NA, 15, NA, 0),
      c(2003, 12, 15, 13, NA, 17, 0)
    )
  )
  expect_silent(as.timespan(as.parttime(middle, format = parse_cdisc_datetime)))
})

test_that("format(), print() and as.character() of such values are silent", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(middle, format = parse_cdisc_datetime)
  expect_silent(shown <- format(x))
  expect_identical(
    unname(gsub('"', "", shown, fixed = TRUE)),
    c("2019-??-07", "????-07-07", "2003-12-15 ??:15", "2003-12-15 13:??:17")
  )
  printed <- expect_silent(utils::capture.output(print(x)))
  expect_identical(
    printed,
    c(
      "<partial_time<YMDhmsZ>[4]> ",
      "[1] \"2019-??-07\"          \"????-07-07\"          \"2003-12-15 ??:15\"   ",
      "[4] \"2003-12-15 13:??:17\" "
    )
  )
  expect_silent(written <- as.character(x))
  expect_identical(written, middle)
})

test_that("the text of such values reads back as the same values", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(middle, format = parse_cdisc_datetime)
  expect_silent(back <- as.parttime(as.character(x), format = parse_cdisc_datetime))
  expect_identical(vctrs::field(back, "pttm_mat"), vctrs::field(x, "pttm_mat"))
})
