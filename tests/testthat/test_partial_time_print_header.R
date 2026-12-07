header <- function(x) {
  trimws(crayon::strip_style(capture.output(vctrs::obj_print_header(x))))
}

test_that("the print header shows the offset that every element shares", {
  cases <- rbind(
    data.frame(
      what = "all UTC",
      first = "2019-01-01T10:00:00Z", second = "2019-06-01T10:00:00",
      expected = "<partial_time<YMDhmsZ>[2]>"
    ),
    data.frame(
      what = "all +05:30",
      first = "2019-01-01T10:00:00+05:30", second = "20190601T100000+0530",
      expected = "<partial_time<YMDhms+05:30>[2]>"
    ),
    data.frame(
      what = "all -04:00",
      first = "2019-01-01T10:00:00-04:00", second = "2019-06-01T10:00:00-04",
      expected = "<partial_time<YMDhms-04:00>[2]>"
    ),
    data.frame(
      what = "mixed",
      first = "2019-01-01T10:00:00-04:00", second = "2019-06-01T10:00:00",
      expected = "<partial_time<YMDhms+tz>[2]>"
    ),
    data.frame(
      what = "mixed by half an hour",
      first = "2019-01-01T10:00:00+05:00", second = "2019-06-01T10:00:00+05:30",
      expected = "<partial_time<YMDhms+tz>[2]>"
    ),
    data.frame(
      what = "a missing element records no offset",
      first = "2019-01-01T10:00:00-04:00", second = NA,
      expected = "<partial_time<YMDhms-04:00>[2]>"
    ),
    data.frame(
      what = "all missing",
      first = NA, second = NA,
      expected = "<partial_time<YMDhms+tz>[2]>"
    )
  )
  withr::local_options(parttime.assume_tz_offset = 0)
  for (i in seq_len(nrow(cases))) {
    x <- as.parttime(c(cases$first[i], cases$second[i]))
    expect_identical(header(x), cases$expected[i], info = cases$what[i])
  }
})

test_that("the print header shows +tz when an offset is unknown", {
  withr::local_options(parttime.assume_tz_offset = NA)
  expect_identical(
    header(as.parttime(c("2019-01-01T10:00:00", "2019"))),
    "<partial_time<YMDhms+tz>[2]>"
  )
  # one known offset beside an unknown one is not shared by every element
  expect_identical(
    header(as.parttime(c("2019-01-01T10:00:00Z", "2019"))),
    "<partial_time<YMDhms+tz>[2]>"
  )
  expect_identical(header(as.parttime("2019")), "<partial_time<YMDhms+tz>[1]>")
})

test_that("the print header of an empty vector and of one element", {
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(header(as.parttime(character(0))), "<partial_time[0]>")
  expect_identical(header(as.parttime("2019")), "<partial_time<YMDhmsZ>[1]>")
  expect_identical(
    header(as.parttime("2019-03-04T10:00+05:30")),
    "<partial_time<YMDhms+05:30>[1]>"
  )
  expect_identical(header(as.parttime(NA)), "<partial_time<YMDhms+tz>[1]>")
})

test_that("the print header takes the assumed offset as the shared one", {
  withr::local_options(parttime.assume_tz_offset = -240)
  expect_identical(
    header(as.parttime(c("2019-01-01T10:00", "2019"))),
    "<partial_time<YMDhms-04:00>[2]>"
  )
})

test_that("offsets are shared when they are the same whole minute", {
  # the text of an offset holds whole minutes, so these all print as +00:00
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- parttime(2015, 4, 13, tzhour = c(-1e-9, 0, 0.008))
  expect_identical(header(x), "<partial_time<YMDhmsZ>[3]>")
  expect_identical(tz_consensus(x), 0)

  expect_identical(tz_consensus(parttime(2015, tzhour = c(5.5, 5.5))), 5.5)
  expect_identical(tz_consensus(parttime(2015, tzhour = c(5.5, 5))), NA_real_)
  expect_identical(tz_consensus(parttime(2015, tzhour = NA)), NA_real_)
  expect_identical(tz_consensus(as.parttime(character(0))), NA_real_)
})

test_that("print() writes the header above the values", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.parttime(c("2019-01-01T10:00:00+05:30", "2019-06-01T10:00:00+05:30"))
  expect_identical(
    trimws(crayon::strip_style(capture.output(print(x)))),
    c(
      "<partial_time<YMDhms+05:30>[2]>",
      "[1] \"2019-01-01 10:00:00+05:30\" \"2019-06-01 10:00:00+05:30\""
    )
  )
})
