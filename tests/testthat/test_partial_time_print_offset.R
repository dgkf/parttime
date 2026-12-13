printed <- function(x, ...) crayon::strip_style(utils::capture.output(print(x, ...)))
plain <- function(x, ...) crayon::strip_style(format(x, ..., quote = FALSE))

test_that("values sharing a non-zero offset print it once, in the header", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2015-04-13T10:30+02:00", "2015-04-13T11:30+02:00"))
    expect_equal(
      printed(x),
      c("<partial_time<YMDhms+2>[2]> ",
        "[1] \"2015-04-13 10:30\" \"2015-04-13 11:30\" ")
    )
    # format() still writes the offset of each value
    expect_equal(plain(x), c("2015-04-13 10:30+02:00", "2015-04-13 11:30+02:00"))

    x <- as.parttime(c("2015-04-13T10:30-05:30", "2015-04-13T11:30-05:30"))
    expect_equal(printed(x)[1], "<partial_time<YMDhms-0530>[2]> ")
    expect_equal(plain(x), c("2015-04-13 10:30-05:30", "2015-04-13 11:30-05:30"))

    x <- as.parttime("2015-04-13T10:30+05:45")
    expect_equal(
      printed(x),
      c("<partial_time<YMDhms+0545>[1]> ", "[1] \"2015-04-13 10:30\" ")
    )
    expect_equal(plain(x), "2015-04-13 10:30+05:45")
  })
})

test_that("values sharing the zero offset print Z in the header", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2015-04-13T10:30Z", "2015-04-13T11:30"))
    expect_equal(
      printed(x),
      c("<partial_time<YMDhmsZ>[2]> ",
        "[1] \"2015-04-13 10:30\" \"2015-04-13 11:30\" ")
    )
  })
})

test_that("values with different offsets print each one", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2015-04-13T10:30+02:00", "2015-04-13T11:30+03:00", "2015-04-13T12:30"))
    expect_equal(
      printed(x),
      c("<partial_time<YMDhms+tz>[3]> ",
        "[1] \"2015-04-13 10:30+02:00\" \"2015-04-13 11:30+03:00\" \"2015-04-13 12:30\"       ")
    )
  })
})

test_that("a missing value does not prevent the values beside it sharing an offset", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2015-04-13T10:30+02:00", NA))
    expect_equal(
      printed(x),
      c("<partial_time<YMDhms+2>[2]> ", "[1] \"2015-04-13 10:30\" NA                 ")
    )
  })
})

test_that("an unknown offset is no shared offset", {
  withr::with_options(list(parttime.assume_tz_offset = NA), {
    x <- as.parttime(c("2015-04-13T10:30", "2015-04-13T11:30"))
    expect_equal(
      printed(x),
      c("<partial_time<YMDhms+tz>[2]> ",
        "[1] \"2015-04-13 10:30\" \"2015-04-13 11:30\" ")
    )
    x <- as.parttime(c("2015-04-13T10:30+02:00", "2015-04-13T11:30"))
    expect_equal(
      printed(x),
      c("<partial_time<YMDhms+tz>[2]> ",
        "[1] \"2015-04-13 10:30+02:00\" \"2015-04-13 11:30\"       ")
    )
  })
})

test_that("print() passes an explicit tz on to format()", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    x <- as.parttime(c("2015-04-13T10:30+02:00", "2015-04-13T11:30+02:00"))
    expect_equal(
      printed(x, tz = TRUE)[2],
      "[1] \"2015-04-13 10:30+02:00\" \"2015-04-13 11:30+02:00\" "
    )
  })
})

test_that("an empty and a wholly missing vector print a header", {
  expect_equal(printed(as.parttime(character(0))), "<partial_time[0]> ")
  expect_equal(
    printed(as.parttime(NA_character_)),
    c("<partial_time<YMDhms+tz>[1]> ", "[1] NA ")
  )
})

test_that("tz_consensus() gives the shared offset in hours, or FALSE", {
  withr::with_options(list(parttime.assume_tz_offset = 0), {
    expect_equal(tz_consensus(as.parttime(c("2015-01-01T10+02", "2016-01-01T10+02"))), 2)
    expect_equal(tz_consensus(as.parttime(c("2015-01-01T10-05:30", "2016"))), FALSE)
    expect_equal(tz_consensus(as.parttime(c("2015-01-01T10-05:30", NA))), -5.5)
    expect_equal(tz_consensus(as.parttime("2015")), 0)
    expect_equal(tz_consensus(as.parttime(character(0))), FALSE)
    expect_equal(tz_consensus(as.parttime(NA_character_)), FALSE)
  })
})
