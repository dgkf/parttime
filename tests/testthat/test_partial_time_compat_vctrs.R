test_that("a partial_time names its type in short", {
  for (x in list(as.parttime(c("2019", NA)), as.parttime(character(0)))) {
    expect_identical(vctrs::vec_ptype_abbr(x), "pttm")
  }
})
