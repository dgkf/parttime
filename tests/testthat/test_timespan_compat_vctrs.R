withr::local_options(
  list(parttime.assume_tz_offset = 0, width = 80),
  .local_envir = teardown_env()
)

printed <- function(code) crayon::strip_style(capture.output(code))

timespan_cases <- function() {
  list(
    several = as.timespan(c("2019", NA, "2019-03", "2020")),
    one = as.timespan("2019-03"),
    missing = as.timespan(NA),
    empty = as.timespan(character(0))
  )
}

test_that("a timespan names its type in full and in short", {
  cases <- timespan_cases()
  for (nm in names(cases)) {
    expect_identical(vctrs::vec_ptype_full(cases[[nm]]), "timespan", info = nm)
    expect_identical(vctrs::vec_ptype_abbr(cases[[nm]]), "tmspn", info = nm)
  }
})

test_that("obj_print_data() writes each timespan after its index", {
  cases <- timespan_cases()
  # three to a line of 80 characters, each padded to the widest
  expected <- list(
    several = c(
      "[1] [2019 \u2014 2020)       NA                  [2019-03 \u2014 2019-04)",
      "[4] [2020 \u2014 2021)       "
    ),
    one = "[1] [2019-03 \u2014 2019-04) ",
    missing = "[1] NA ",
    empty = character(0)
  )
  for (nm in names(cases)) {
    expect_identical(printed(vctrs::obj_print_data(cases[[nm]])), expected[[nm]], info = nm)
  }
  # one to a line when two do not fit
  expect_identical(
    printed(vctrs::obj_print_data(as.timespan(c("2019-03-04T10:30:15", "2019")))),
    c(
      "[1] [2019-03-04 10:30:15 \u2014 2019-03-04 10:30:15]",
      "[2] [2019 \u2014 2020)                               "
    )
  )
  # the value comes back, invisibly, as from any print method
  for (nm in names(cases)) {
    capture.output(out <- withVisible(vctrs::obj_print_data(cases[[nm]])))
    expect_identical(out$value, cases[[nm]], info = nm)
    expect_false(out$visible, info = nm)
  }
})

test_that("obj_print_footer() counts the timespans past max.print", {
  x <- as.timespan(c("2019", "2020", "2021", "2022"))
  cases <- rbind(
    data.frame(max.print = 1, omitted = 3),
    data.frame(max.print = 2, omitted = 2),
    data.frame(max.print = 3, omitted = 1)
  )
  for (i in seq_len(nrow(cases))) {
    withr::with_options(list(max.print = cases$max.print[i]), {
      expect_identical(
        printed(vctrs::obj_print_footer(x)),
        sprintf("[ reached getOption(\"max.print\") -- omitted %d entries ]", cases$omitted[i])
      )
    })
  }
  # nothing is written when every timespan was printed
  for (enough in c(4, 5, 99999)) {
    withr::with_options(list(max.print = enough), {
      expect_identical(printed(vctrs::obj_print_footer(x)), character(0))
    })
  }
  withr::with_options(list(max.print = 2), {
    expect_identical(printed(vctrs::obj_print_footer(x[0])), character(0))
    expect_identical(printed(vctrs::obj_print_footer(x[1])), character(0))
  })
})

test_that("print() writes the type and length above the timespans", {
  cases <- timespan_cases()
  expect_identical(
    printed(print(cases$one)),
    c("<timespan[1]>", "[1] [2019-03 \u2014 2019-04) ")
  )
  expect_identical(printed(print(cases$missing)), c("<timespan[1]>", "[1] NA "))
  expect_identical(printed(print(cases$empty)), "<timespan[0]>")
  expect_identical(
    printed(print(cases$several)),
    c(
      "<timespan[4]>",
      "[1] [2019 \u2014 2020)       NA                  [2019-03 \u2014 2019-04)",
      "[4] [2020 \u2014 2021)       "
    )
  )
})

test_that("print() stops at max.print and says how many timespans it left out", {
  x <- as.timespan(c("2019", "2020", "2021", "2022"))
  footer <- "[ reached getOption(\"max.print\") -- omitted %d entries ]"
  withr::with_options(list(max.print = 2), {
    expect_identical(
      printed(print(x)),
      c("<timespan[4]>", "[1] [2019 \u2014 2020) [2020 \u2014 2021) ", sprintf(footer, 2L))
    )
    # the footer ends its line, so what is printed next starts a new one
    expect_identical(
      printed({
        print(x)
        cat("next\n")
      })[4],
      "next"
    )
    # nothing is left out of a vector within the limit
    expect_identical(
      printed(print(x[1:2])),
      c("<timespan[2]>", "[1] [2019 \u2014 2020) [2020 \u2014 2021) ")
    )
  })
  withr::with_options(list(max.print = 1), {
    expect_identical(
      printed(print(x)),
      c("<timespan[4]>", "[1] [2019 \u2014 2020) ", sprintf(footer, 3L))
    )
  })
})
