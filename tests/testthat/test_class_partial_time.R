withr::local_options(parttime.assume_tz_offset = NULL)

test_that("missing partial_time carries no UTC offset across every constructor", {
  na_chr <- as.parttime(NA_character_)
  na_mat <- as.parttime(cbind(
    year = NA, month = NA, day = NA,
    hour = NA, min = NA, sec = NA, tzhour = 0
  ))

  constructors <- list(
    parttime = parttime(NA),
    parttime_offset = parttime(NA, tzhour = 5),
    character = na_chr,
    logical = as.parttime(NA),
    matrix = na_mat,
    Date = as.parttime(as.Date(NA)),
    POSIXct = as.parttime(as.POSIXct(NA, tz = "UTC")),
    POSIXlt = as.parttime(as.POSIXlt(NA, tz = "UTC"))
  )

  for (nm in names(constructors)) {
    val <- constructors[[nm]]
    expect_identical(val, na_chr, info = nm)
    expect_identical(is.na(val), TRUE, info = nm)
    expect_identical(vctrs::vec_detect_missing(val), TRUE, info = nm)
    expect_identical(unname(val[, "tzhour"]), NA_real_, info = nm)
  }

  expect_identical(vctrs::vec_detect_missing(parttime(c(NA, 2019))), c(TRUE, FALSE))
  expect_identical(includes(parttime(NA), as.parttime(NA_character_)), TRUE)
  expect_identical(includes(parttime(NA), parttime(2019, tzhour = 5)), TRUE)
  expect_identical(length(vctrs::vec_unique(c(parttime(NA), na_chr))), 1L)
})

test_that("parttime() rejects non-numeric field arguments with a typed error", {
  bad_inputs <- list(
    factor = factor("2019"),
    logical = TRUE,
    Date = as.Date("2019-01-01"),
    POSIXct = as.POSIXct("2019-01-01", tz = "UTC"),
    POSIXlt = as.POSIXlt("2019-01-01", tz = "UTC"),
    difftime = as.difftime(1, units = "hours"),
    list = list(2019),
    character = "2019"
  )

  for (nm in names(bad_inputs)) {
    expect_error(
      parttime(year = bad_inputs[[nm]]),
      regexp = "`year`",
      class = "parttime_invalid_field_type",
      info = nm
    )
    expect_error(
      parttime(year = 2019, month = bad_inputs[[nm]]),
      regexp = "`month`",
      class = "parttime_invalid_field_type",
      info = nm
    )
  }

  expect_identical(fields_of(parttime(NA)), fields_of(as.parttime(NA_character_)))
  expect_identical(fields_of(parttime(NA_integer_)), fields_of(as.parttime(NA_character_)))
  expect_identical(fields_of(parttime(2019L, NA_integer_)), fields_of(as.parttime("2019")))
  expect_identical(fields_of(parttime(year = I(2019))), fields_of(as.parttime("2019")))
  expect_identical(
    fields_of(parttime(year = I(2019L), month = I(3L))),
    fields_of(as.parttime("2019-03"))
  )
  expect_identical(fields_of(parttime(year = I(NA))), fields_of(as.parttime(NA_character_)))
})
