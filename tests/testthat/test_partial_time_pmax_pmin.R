# Text written without an offset is read as UTC, the package default, whatever
# an earlier test file left in the option.
withr::local_options(parttime.assume_tz_offset = NULL)

# Pairs of complete values, with the UTC instant of each worked out by hand.
# In several the later value is the one written with the earlier clock time.
pm_cases <- rbind(
  data.frame(
    x = "2020-01-01T10:00:00+05:00", x_utc = "2020-01-01 05:00:00",
    y = "2020-01-01T08:00:00Z", y_utc = "2020-01-01 08:00:00"
  ),
  data.frame(
    x = "2020-01-01T03:00:00Z", x_utc = "2020-01-01 03:00:00",
    y = "2019-12-31T23:00:00-05:00", y_utc = "2020-01-01 04:00:00"
  ),
  data.frame(
    x = "2020-01-01T00:30:00+05:30", x_utc = "2019-12-31 19:00:00",
    y = "2019-12-31T20:00:00Z", y_utc = "2019-12-31 20:00:00"
  ),
  data.frame(
    x = "2019-12-31T20:15:00-05:45", x_utc = "2020-01-01 02:00:00",
    y = "2020-01-01T01:00:00Z", y_utc = "2020-01-01 01:00:00"
  ),
  data.frame(
    x = "2019-06-15T12:00:00Z", x_utc = "2019-06-15 12:00:00",
    y = "2021-06-15T12:00:00Z", y_utc = "2021-06-15 12:00:00"
  ),
  data.frame(
    x = "2022-03-04T05:06:07Z", x_utc = "2022-03-04 05:06:07",
    y = "2021-03-04T05:06:07Z", y_utc = "2021-03-04 05:06:07"
  ),
  data.frame(
    x = "2020-01-01T12:00:00+14:00", x_utc = "2019-12-31 22:00:00",
    y = "2019-12-31T13:00:00-12:00", y_utc = "2020-01-01 01:00:00"
  )
)
pm_cases$x_later <- as.POSIXct(pm_cases$x_utc, tz = "UTC") > as.POSIXct(pm_cases$y_utc, tz = "UTC")

test_that("parttime does not mask pmax() and pmin()", {
  expect_false("pmax" %in% getNamespaceExports("parttime"))
  expect_false("pmin" %in% getNamespaceExports("parttime"))
  expect_false(exists("pmax", envir = asNamespace("parttime"), inherits = FALSE))
  expect_false(exists("pmin", envir = asNamespace("parttime"), inherits = FALSE))
  expect_identical(pmax, base::pmax)
  expect_identical(pmin, base::pmin)
})

test_that("pmax() and pmin() of equal lengths pick by the time denoted", {
  x <- as.parttime(pm_cases$x)
  y <- as.parttime(pm_cases$y)
  later <- ifelse(pm_cases$x_later, pm_cases$x, pm_cases$y)
  earlier <- ifelse(pm_cases$x_later, pm_cases$y, pm_cases$x)

  expect_s3_class(pmax(x, y), "partial_time")
  expect_identical(field_matrix(pmax(x, y)), field_matrix(as.parttime(later)))
  expect_identical(field_matrix(pmax(y, x)), field_matrix(as.parttime(later)))
  expect_identical(field_matrix(pmin(x, y)), field_matrix(as.parttime(earlier)))
  expect_identical(field_matrix(pmin(y, x)), field_matrix(as.parttime(earlier)))
  expect_identical(field_matrix(pmax(x, y, na.rm = TRUE)), field_matrix(as.parttime(later)))
  expect_identical(field_matrix(pmin(x, y, na.rm = TRUE)), field_matrix(as.parttime(earlier)))
})

test_that("pmax() and pmin() agree with `<`, max() and min() on complete values", {
  x <- as.parttime(pm_cases$x)
  y <- as.parttime(pm_cases$y)
  n <- length(x)

  expect_identical(as.logical(pmax(x, y) < x), rep(FALSE, n))
  expect_identical(as.logical(pmax(x, y) < y), rep(FALSE, n))
  expect_identical(as.logical(x < pmin(x, y)), rep(FALSE, n))
  expect_identical(as.logical(y < pmin(x, y)), rep(FALSE, n))

  for (i in seq_len(n)) {
    expect_identical(field_matrix(pmax(x, y)[i]), field_matrix(max(x[i], y[i])), info = i)
    expect_identical(field_matrix(pmin(x, y)[i]), field_matrix(min(x[i], y[i])), info = i)
  }
})

test_that("pmax() and pmin() recycle", {
  x <- as.parttime(c("2019-01-01", "2021-01-01", "2020-06-15", "2022-01-01"))
  one <- as.parttime("2020-06-15")

  larger <- as.parttime(c("2020-06-15", "2021-01-01", "2020-06-15", "2022-01-01"))
  smaller <- as.parttime(c("2019-01-01", "2020-06-15", "2020-06-15", "2020-06-15"))
  expect_identical(field_matrix(pmax(x, one)), field_matrix(larger))
  expect_identical(field_matrix(pmax(one, x)), field_matrix(larger))
  expect_identical(field_matrix(pmin(x, one)), field_matrix(smaller))
  expect_identical(field_matrix(pmin(one, x)), field_matrix(smaller))

  # a length that divides the other
  two <- as.parttime(c("2020-06-15", "2018-01-01"))
  expect_identical(
    field_matrix(pmax(x, two)),
    field_matrix(as.parttime(c("2020-06-15", "2021-01-01", "2020-06-15", "2022-01-01")))
  )
  expect_identical(
    field_matrix(pmin(two, x)),
    field_matrix(as.parttime(c("2019-01-01", "2018-01-01", "2020-06-15", "2018-01-01")))
  )

  # one that does not is recycled with the warning base R gives
  expect_warning(
    out <- pmax(x[1:3], two),
    "an argument will be fractionally recycled",
    fixed = TRUE
  )
  expect_identical(
    field_matrix(out),
    field_matrix(as.parttime(c("2020-06-15", "2021-01-01", "2020-06-15")))
  )

  # more than two arguments
  expect_identical(
    field_matrix(pmax(x, one, as.parttime("2021-06-01"))),
    field_matrix(as.parttime(c("2021-06-01", "2021-06-01", "2021-06-01", "2022-01-01")))
  )
  expect_identical(
    field_matrix(pmin(x, one, as.parttime("2019-06-01"))),
    field_matrix(as.parttime(c("2019-01-01", "2019-06-01", "2019-06-01", "2019-06-01")))
  )
})

test_that("pmax() and pmin() treat a missing value as base R does", {
  x <- as.parttime(c("2019-01-01", NA, "2020-06-15", NA))
  y <- as.parttime(c(NA, "2020-01-01", "2021-01-01", NA))

  expect_identical(is.na(pmax(x, y)), c(TRUE, TRUE, FALSE, TRUE))
  expect_identical(year_field(pmax(x, y)), c(NA, NA, 2021, NA))
  expect_identical(is.na(pmin(x, y)), c(TRUE, TRUE, FALSE, TRUE))
  expect_identical(year_field(pmin(x, y)), c(NA, NA, 2020, NA))

  expect_identical(is.na(pmax(x, y, na.rm = TRUE)), c(FALSE, FALSE, FALSE, TRUE))
  expect_identical(year_field(pmax(x, y, na.rm = TRUE)), c(2019, 2020, 2021, NA))
  expect_identical(is.na(pmin(x, y, na.rm = TRUE)), c(FALSE, FALSE, FALSE, TRUE))
  expect_identical(year_field(pmin(x, y, na.rm = TRUE)), c(2019, 2020, 2020, NA))

  # the same answers as for the years alone
  expect_identical(year_field(pmax(x, y)), pmax(year_field(x), year_field(y)))
  expect_identical(year_field(pmin(x, y, na.rm = TRUE)), pmin(year_field(x), year_field(y), na.rm = TRUE))
})

test_that("pmax() and pmin() of empty and one-element vectors", {
  empty <- as.parttime(character(0))
  expect_s3_class(pmax(empty, empty), "partial_time")
  expect_identical(length(pmax(empty, empty)), 0L)
  expect_identical(length(pmin(empty, empty)), 0L)
  expect_identical(length(pmax(empty, as.parttime("2020-01-01"))), 0L)

  one <- as.parttime("2020-01-01T10:00:00+05:00")
  other <- as.parttime("2020-01-01T08:00:00Z")
  expect_identical(field_matrix(pmax(one)), field_matrix(one))
  expect_identical(field_matrix(pmax(one, other)), field_matrix(other))
  expect_identical(field_matrix(pmin(one, other)), field_matrix(one))
})

test_that("where `<` cannot tell, pmax() and pmin() keep the first argument", {
  x <- as.parttime(c("2017", "2017-01-01"))
  y <- as.parttime(c("2017-01", "2017-01"))
  expect_identical(as.logical(x < y), c(NA, NA))

  expect_identical(field_matrix(pmax(x, y)), field_matrix(x))
  expect_identical(field_matrix(pmax(y, x)), field_matrix(y))
  expect_identical(field_matrix(pmin(x, y)), field_matrix(x))
  expect_identical(field_matrix(pmin(y, x)), field_matrix(y))

  # na.rm is about wholly missing values, so it changes nothing here
  expect_identical(field_matrix(pmax(x, y, na.rm = TRUE)), field_matrix(x))

  # a partial value that `<` can place is placed
  z <- as.parttime(c("2018-03", "2016"))
  expect_identical(field_matrix(pmax(x, z)), field_matrix(as.parttime(c("2018-03", "2017-01-01"))))
  expect_identical(field_matrix(pmin(x, z)), field_matrix(as.parttime(c("2017", "2016"))))
})

test_that("with no offset assumed, values a day apart are left to the first argument", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- as.parttime(c("2014", "2014"))
  y <- as.parttime(c("2015-01", "2015-01-03"))
  expect_identical(as.logical(x < y), c(NA, TRUE))
  expect_identical(field_matrix(pmax(x, y)), field_matrix(c(x[1], y[2])))
  expect_identical(field_matrix(pmax(y, x)), field_matrix(y))
  expect_identical(field_matrix(pmin(x, y)), field_matrix(x))
})

# A Date or a POSIXct after the first argument is compared as as.parttime()
# reads it, because `<` is defined between a partial_time and either class.
pm_other_classes <- list(
  "one Date" = as.Date("2020-06-15"),
  "Dates" = as.Date(c("2018-05-05", "2021-01-02", "2020-06-15", "2022-01-01")),
  "one POSIXct" = as.POSIXct("2020-06-15 12:00:00", tz = "UTC"),
  "POSIXcts" = as.POSIXct(
    c("2018-05-05 01:00:00", "2021-01-01 00:00:01", "2020-06-15 00:00:00", "2022-01-01 05:00:01"),
    tz = "UTC"
  )
)

test_that("pmax() and pmin() take a Date or a POSIXct after a partial_time", {
  x <- as.parttime(c("2019-01-01", "2021-01-01", "2020-06-15", "2022-01-01T10:00:00+05:00"))

  for (nm in names(pm_other_classes)) {
    d <- pm_other_classes[[nm]]
    expect_s3_class(pmax(x, d), "partial_time")
    expect_identical(field_matrix(pmax(x, d)), field_matrix(pmax(x, as.parttime(d))), info = nm)
    expect_identical(field_matrix(pmin(x, d)), field_matrix(pmin(x, as.parttime(d))), info = nm)
  }

  # the values themselves.  A Date is a day with no time of day, so `<` cannot
  # place a time within that day against it and the first argument is kept
  # (the fourth element with "Dates"); the same holds for a day against a
  # POSIXct within it (the second and third elements with "POSIXcts").
  expect_identical(
    field_matrix(pmax(x, pm_other_classes[["one Date"]])),
    field_matrix(as.parttime(c("2020-06-15", "2021-01-01", "2020-06-15", "2022-01-01T10:00:00+05:00")))
  )
  expect_identical(
    field_matrix(pmin(x, pm_other_classes[["Dates"]])),
    field_matrix(as.parttime(c("2018-05-05", "2021-01-01", "2020-06-15", "2022-01-01T10:00:00+05:00")))
  )
  # 10:00 at +05:00 is 05:00 UTC, a second before the fourth POSIXct
  expect_identical(
    field_matrix(pmax(x, pm_other_classes[["POSIXcts"]])),
    field_matrix(c(x[1:3], as.parttime(pm_other_classes[["POSIXcts"]][4])))
  )
  expect_identical(
    field_matrix(pmin(x, pm_other_classes[["POSIXcts"]])),
    field_matrix(c(as.parttime(pm_other_classes[["POSIXcts"]][1]), x[2:4]))
  )
})

test_that("pmax() and pmin() with a Date or a POSIXct: empty, missing and one element", {
  empty <- as.parttime(character(0))
  expect_s3_class(pmax(empty, as.Date(character(0))), "partial_time")
  expect_identical(length(pmax(empty, as.Date(character(0)))), 0L)
  expect_identical(length(pmin(empty, as.POSIXct(character(0), tz = "UTC"))), 0L)

  one <- as.parttime("2020-01-01T10:00:00+05:00")
  later <- as.POSIXct("2020-01-01 08:00:00", tz = "UTC")
  expect_identical(field_matrix(pmax(one, later)), field_matrix(as.parttime(later)))
  expect_identical(field_matrix(pmin(one, later)), field_matrix(one))
  expect_identical(field_matrix(pmax(one, as.Date("2019-12-31"))), field_matrix(one))

  expect_identical(is.na(pmax(one, as.Date(NA))), TRUE)
  expect_identical(is.na(pmin(one, as.POSIXct(NA, tz = "UTC"))), TRUE)
  expect_identical(field_matrix(pmax(one, as.Date(NA), na.rm = TRUE)), field_matrix(one))
})
