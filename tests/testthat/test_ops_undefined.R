undefined_op_message <- function(op, class1, class2) {
  sprintf("'%s' is not defined for \"%s\" and \"%s\" objects", op, class1, class2)
}

arith_and_logic_ops <- c("+", "-", "*", "/", "^", "%%", "%/%", "&", "|")

test_that("an operator a partial_time does not define stops once and names it", {
  x <- as.parttime(c("2019", "2021"))
  others <- list(
    partial_time = as.parttime(c("2018", "2020")),
    numeric = 1,
    difftime = as.difftime(1, units = "days"),
    Date = as.Date("2020-06-01"),
    POSIXct = as.POSIXct("2020-06-01 12:00:00", tz = "UTC"),
    character = "2020"
  )

  # a warning raised before the error is an error here, with another message
  withr::local_options(warn = 2)
  for (type in names(others)) {
    for (op in arith_and_logic_ops) {
      expect_error(
        do.call(op, list(x, others[[type]])),
        undefined_op_message(op, "partial_time", type),
        fixed = TRUE,
        info = paste("x", op, type)
      )
      expect_error(
        do.call(op, list(others[[type]], x)),
        undefined_op_message(op, type, "partial_time"),
        fixed = TRUE,
        info = paste(type, op, "x")
      )
    }
  }
})

test_that("a unary operator on a partial_time stops once and names it", {
  x <- as.parttime(c("2019", "2021"))

  withr::local_options(warn = 2)
  for (op in c("-", "+", "!")) {
    expect_error(
      do.call(op, list(x)),
      sprintf("unary '%s' is not defined for \"partial_time\" objects", op),
      fixed = TRUE,
      info = op
    )
  }
})

test_that("diff() of a partial_time stops on the subtraction it needs", {
  withr::local_options(warn = 2)
  expect_error(
    diff(as.parttime(c("2019", "2021"))),
    undefined_op_message("-", "partial_time", "partial_time"),
    fixed = TRUE
  )
})

test_that("an undefined operator stops for degenerate partial_time values too", {
  values <- list(
    empty = as.parttime(character(0)),
    missing = as.parttime(NA),
    one = as.parttime("2019")
  )

  withr::local_options(warn = 2)
  for (how in names(values)) {
    expect_error(
      values[[how]] - values[[how]],
      undefined_op_message("-", "partial_time", "partial_time"),
      fixed = TRUE,
      info = how
    )
    expect_error(
      -values[[how]],
      "unary '-' is not defined for \"partial_time\" objects",
      fixed = TRUE,
      info = how
    )
  }
})

test_that("an operator a timespan does not define stops once and names it", {
  ts <- as.timespan(as.parttime(c("2019", "2021")))
  others <- list(
    timespan = as.timespan(as.parttime(c("2018", "2020"))),
    numeric = 1,
    difftime = as.difftime(1, units = "days")
  )

  withr::local_options(warn = 2)
  for (type in names(others)) {
    # two timespans have `==` and `!=`; anything else beside a timespan does not
    ops <- c(arith_and_logic_ops, if (type != "timespan") c("==", "!="))
    for (op in ops) {
      expect_error(
        do.call(op, list(ts, others[[type]])),
        undefined_op_message(op, "timespan", type),
        fixed = TRUE,
        info = paste("timespan", op, type)
      )
      expect_error(
        do.call(op, list(others[[type]], ts)),
        undefined_op_message(op, type, "timespan"),
        fixed = TRUE,
        info = paste(type, op, "timespan")
      )
    }
  }

  for (op in c("-", "+", "!")) {
    expect_error(
      do.call(op, list(ts)),
      sprintf("unary '%s' is not defined for \"timespan\" objects", op),
      fixed = TRUE,
      info = op
    )
  }
})

test_that("the ordering of a timespan with another type stops once and names it", {
  ts <- as.timespan(as.parttime(c("2019", "2021")))
  others <- list(
    partial_time = as.parttime("2020"),
    numeric = 1,
    character = "2020",
    Date = as.Date("2020-06-01"),
    POSIXct = as.POSIXct("2020-06-01 12:00:00", tz = "UTC")
  )

  withr::local_options(warn = 2)
  for (type in names(others)) {
    for (op in c("<", "<=", ">", ">=")) {
      expect_error(
        do.call(op, list(ts, others[[type]])),
        undefined_op_message(op, "timespan", type),
        fixed = TRUE,
        info = paste("timespan", op, type)
      )
    }
  }
})

test_that("the ordering of two timespans still answers", {
  earlier <- as.timespan(as.parttime(c("2019", NA)))
  later <- as.timespan(as.parttime(c("2021", "2021")))

  expect_identical(as.logical(earlier < later), c(TRUE, NA))
  expect_identical(as.logical(earlier >= later), c(FALSE, NA))
  expect_identical(
    as.logical(as.timespan(as.parttime(character(0))) < as.timespan(as.parttime(character(0)))),
    logical(0)
  )
})

test_that("adding a lubridate Period reaches its own method in either order", {
  x <- as.parttime("2019-03-04")

  expect_true(methods::existsMethod("+", methods::signature("partial_time", "Period")))
  later <- x + lubridate::days(1)
  expect_identical(unname(vctrs::field(later, "pttm_mat")[, "day"]), 5)
  expect_identical(
    unname(vctrs::field(lubridate::days(1) + x, "pttm_mat")),
    unname(vctrs::field(later, "pttm_mat"))
  )
})
