recycling_cases <- function() {
  rbind(
    data.frame(op = "<", short_right = I(list(c(TRUE, FALSE))), short_left = I(list(c(FALSE, TRUE)))),
    data.frame(op = "<=", short_right = I(list(c(TRUE, FALSE))), short_left = I(list(c(FALSE, TRUE)))),
    data.frame(op = ">", short_right = I(list(c(FALSE, TRUE))), short_left = I(list(c(TRUE, FALSE)))),
    data.frame(op = ">=", short_right = I(list(c(FALSE, TRUE))), short_left = I(list(c(TRUE, FALSE)))),
    data.frame(op = "==", short_right = I(list(c(FALSE, FALSE))), short_left = I(list(c(FALSE, FALSE)))),
    data.frame(op = "!=", short_right = I(list(c(TRUE, TRUE))), short_left = I(list(c(TRUE, TRUE))))
  )
}

# the answer at every resolution, without the names of the matrix that holds it
by_field <- function(cmp) {
  unname(attr(cmp, "pttm_lgl"))
}

test_that("every comparison recycles a side of length one, on either side", {
  long <- as.parttime(c("2019", "2021"))
  short <- as.parttime("2020")
  repeated <- as.parttime(c("2020", "2020"))
  cases <- recycling_cases()

  for (i in seq_len(nrow(cases))) {
    op <- cases$op[i]

    right <- do.call(op, list(long, short))
    expect_s3_class(right, "partial_time_logical")
    expect_identical(as.logical(right), cases$short_right[[i]], info = paste("long", op, "short"))
    expect_identical(
      by_field(right),
      by_field(do.call(op, list(long, repeated))),
      info = paste("long", op, "short")
    )

    left <- do.call(op, list(short, long))
    expect_s3_class(left, "partial_time_logical")
    expect_identical(as.logical(left), cases$short_left[[i]], info = paste("short", op, "long"))
    expect_identical(
      by_field(left),
      by_field(do.call(op, list(repeated, long))),
      info = paste("short", op, "long")
    )
  }
})

test_that("a missing value of length one is recycled as a missing value", {
  long <- as.parttime(c("2019", "2021"))

  for (op in recycling_cases()$op) {
    expect_identical(as.logical(do.call(op, list(long, as.parttime(NA)))), c(NA, NA), info = op)
    expect_identical(as.logical(do.call(op, list(as.parttime(NA), long))), c(NA, NA), info = op)
  }
})

test_that("lengths that do not recycle are an error for every comparison", {
  two <- as.parttime(c("2019", "2021"))
  three <- as.parttime(c("2019", "2020", "2021"))
  none <- as.parttime(character(0))

  for (op in recycling_cases()$op) {
    expect_error(
      do.call(op, list(two, three)),
      "Can't recycle `e1` (size 2) to match `e2` (size 3)",
      fixed = TRUE,
      class = "vctrs_error_incompatible_size",
      info = op
    )
    expect_error(
      do.call(op, list(three, two)),
      "Can't recycle `e1` (size 3) to match `e2` (size 2)",
      fixed = TRUE,
      class = "vctrs_error_incompatible_size",
      info = op
    )
    expect_error(
      do.call(op, list(two, none)),
      "Can't recycle `e1` (size 2) to match `e2` (size 0)",
      fixed = TRUE,
      class = "vctrs_error_incompatible_size",
      info = op
    )
  }
})

test_that("an empty side and a side of length one give an empty comparison", {
  one <- as.parttime("2020")
  none <- as.parttime(character(0))

  for (op in recycling_cases()$op) {
    expect_identical(as.logical(do.call(op, list(one, none))), logical(0), info = op)
    expect_identical(as.logical(do.call(op, list(none, one))), logical(0), info = op)
    expect_identical(as.logical(do.call(op, list(none, none))), logical(0), info = op)
  }
})

test_that("a comparison of one element with one element is unchanged", {
  expect_identical(as.logical(as.parttime("2019") < as.parttime("2020")), TRUE)
  expect_identical(as.logical(as.parttime("2019") == as.parttime("2020")), FALSE)
})

test_that("the ordering of timespans recycles a side of length one", {
  long <- as.timespan(as.parttime(c("2019", "2021")))
  short <- as.timespan(as.parttime("2020"))

  expect_identical(as.logical(long < short), c(TRUE, FALSE))
  expect_identical(as.logical(short < long), c(FALSE, TRUE))
  expect_identical(as.logical(long <= short), c(TRUE, FALSE))
  expect_identical(as.logical(long > short), c(FALSE, TRUE))
  expect_identical(as.logical(short >= long), c(TRUE, FALSE))
  expect_error(
    long < as.timespan(as.parttime(c("2019", "2020", "2021"))),
    class = "vctrs_error_incompatible_size"
  )
})
