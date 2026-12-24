# Every accessor of a partial_time: the field it reads, what it reads from
# "2019-03-04T05:06:07" at UTC, an in-range value to assign, and whether
# lubridate's function of the same name reaches a parttime method.  lubridate's
# `tz<-` is not a generic (it calls `force_tz()`), so it cannot.
accessors <- rbind(
  data.frame(name = "year", field = "year", reads = 2019, assign = 2020, lubridate_setter = TRUE),
  data.frame(name = "month", field = "month", reads = 3, assign = 4, lubridate_setter = TRUE),
  data.frame(name = "mday", field = "day", reads = 4, assign = 5, lubridate_setter = TRUE),
  data.frame(name = "day", field = "day", reads = 4, assign = 6, lubridate_setter = TRUE),
  data.frame(name = "hour", field = "hour", reads = 5, assign = 7, lubridate_setter = TRUE),
  data.frame(name = "minute", field = "min", reads = 6, assign = 8, lubridate_setter = TRUE),
  data.frame(name = "second", field = "sec", reads = 7, assign = 9.5, lubridate_setter = TRUE),
  data.frame(name = "tz", field = "tzhour", reads = 0, assign = 330, lubridate_setter = FALSE)
)

parttime_namespace_file <- function() {
  root <- system.file(package = "parttime")
  parseNamespaceFile(basename(root), dirname(root))
}

accessor_example <- function() {
  withr::local_options(list(parttime.assume_tz_offset = 0))
  as.parttime("2019-03-04T05:06:07")
}

# the fields of `x` in the units the accessors use: the offset is in minutes
accessor_fields <- function(x) {
  fmat <- unname(vctrs::field(x, "pttm_mat"))
  fmat[, 7] <- fmat[, 7] * 60
  fmat
}

test_that("NAMESPACE registers the replacement methods and exports none by name", {
  ns <- parttime_namespace_file()

  # an exported method is reachable past its generic, as `day<-.partial_time`
  expect_identical(grep("<-.", ns$exports, fixed = TRUE, value = TRUE), character(0))

  # the day and offset setters are S3 generics of parttime's; the others are
  # lubridate's S4 generics, with S4 methods and no S3 method left to reach
  registered <- paste(ns$S3methods[, 1], ns$S3methods[, 2])
  s3 <- paste0(c("mday", "day", "tz"), "<-")
  s4 <- paste0(c("year", "month", "hour", "minute", "second"), "<-")
  expect_identical(setdiff(paste(s3, "partial_time"), registered), character(0))
  expect_identical(intersect(paste(s4, "partial_time"), registered), character(0))
  for (f in c(s4, "day<-")) {
    expect_true(methods::existsMethod(f, "partial_time", where = asNamespace("parttime")), info = f)
  }
})

test_that("the accessor table lists every accessor the package exports", {
  ns <- parttime_namespace_file()
  # the year, month, hour, minute and second setters are lubridate's S4
  # generics, exported with their methods
  exported <- unique(c(ns$exports, ns$exportMethods))
  setters <- grep("<-$", exported, value = TRUE)
  expect_identical(
    sort(grep("<-$", getNamespaceExports("parttime"), value = TRUE)),
    sort(paste0(c("year", "month", "mday", "day", "hour", "minute", "second", "tz"), "<-"))
  )
  expect_identical(sort(sub("<-$", "", setters)), sort(accessors$name))
  expect_identical(setdiff(accessors$name, exported), character(0))
})

test_that("every accessor reads its field of a partial_time", {
  x <- accessor_example()
  for (i in seq_len(nrow(accessors))) {
    name <- accessors$name[i]
    expect_identical(
      unname(getExportedValue("parttime", name)(x)), accessors$reads[i],
      info = name
    )
    expect_identical(
      unname(getExportedValue("lubridate", name)(x)), accessors$reads[i],
      info = paste0("lubridate::", name)
    )
  }
})

test_that("every replacement accessor writes its field of a partial_time and no other", {
  x <- accessor_example()
  for (i in seq_len(nrow(accessors))) {
    name <- accessors$name[i]
    setter <- paste0(name, "<-")
    expected <- accessor_fields(x)
    expected[, match(accessors$field[i], colnames(vctrs::field(x, "pttm_mat")))] <- accessors$assign[i]

    set <- getExportedValue("parttime", setter)(x, accessors$assign[i])
    expect_s3_class(set, "partial_time")
    expect_identical(accessor_fields(set), expected, info = setter)
    expect_identical(
      unname(getExportedValue("parttime", name)(set)), accessors$assign[i],
      info = setter
    )

    if (accessors$lubridate_setter[i]) {
      set <- getExportedValue("lubridate", setter)(x, accessors$assign[i])
      expect_identical(accessor_fields(set), expected, info = paste0("lubridate::", setter))
    }
  }
})

test_that("`mday(x) <- value` and `day(x) <- value` assign the day of the month", {
  x <- accessor_example()
  mday(x) <- 15
  expect_identical(unname(mday(x)), 15)
  expect_identical(unname(day(x)), 15)

  day(x) <- 16
  expect_identical(unname(mday(x)), 16)
})

test_that("the accessors keep an empty vector empty and read a missing value as NA", {
  empty <- as.parttime(character(0))
  missing <- as.parttime(NA)
  for (i in seq_len(nrow(accessors))) {
    name <- accessors$name[i]
    getter <- getExportedValue("parttime", name)
    setter <- getExportedValue("parttime", paste0(name, "<-"))

    expect_identical(unname(getter(empty)), numeric(0), info = name)
    expect_identical(length(setter(empty, accessors$assign[i])), 0L, info = name)

    if (name != "tz") expect_identical(unname(getter(missing)), NA_real_, info = name)
    expect_identical(unname(getter(setter(missing, accessors$assign[i]))), accessors$assign[i], info = name)
  }
})

test_that("an accessor has no method for a timespan", {
  span <- as.timespan(accessor_example())
  expect_error(year(span), class = "parttime_timespan_unsupported")
  expect_error(tz(span), class = "parttime_timespan_unsupported")
  setters <- c("year<-", "month<-", "day<-", "mday<-", "hour<-", "minute<-", "second<-", "tz<-")
  for (setter in setters) {
    expect_error(
      getExportedValue("parttime", setter)(span, value = 1),
      class = "parttime_timespan_unsupported",
      info = setter
    )
  }
})

test_that("the method generators build a getter and a setter for one field", {
  # the methods are built from these when the package loads
  x <- accessor_example()
  expect_identical(unname(gen_get_field_fn("month")(x)), 3)
  expect_identical(unname(gen_get_field_fn("month")(gen_set_field_fn("month")(x, 5))), 5)
})

test_that("a partial_time accessor refuses an argument beyond x", {
  x <- as.parttime("2020-03-01T00:00Z")
  getters <- c("year", "month", "mday", "day", "hour", "minute", "second", "tz")
  for (getter in getters) {
    f <- getExportedValue("parttime", getter)
    expect_error(f(x, foo = 1), class = "parttime_invalid_argument", info = getter)
    expect_error(f(x, "junk"), class = "parttime_invalid_argument", info = getter)
  }
  expect_error(month(x, label = TRUE), class = "parttime_invalid_argument")
  # reached through lubridate's generics as well
  expect_error(lubridate::month(x, label = TRUE), class = "parttime_invalid_argument")
  expect_identical(unname(month(x)), 3)
})
