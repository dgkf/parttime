by_field <- function(cmp) {
  unname(attr(cmp, "pttm_lgl")[, c("year", "month", "day", "hour", "min", "sec"), drop = FALSE])
}

test_that("two timespans are equal when they denote the same interval", {
  withr::local_options(parttime.assume_tz_offset = 0)
  y2019 <- as.timespan("2019")
  expect_identical(as.logical(y2019 == y2019), TRUE)
  expect_identical(as.logical(y2019 == timespan("2019", "2020")), TRUE)
  expect_identical(
    as.logical(y2019 == timespan("2019-01-01T00:00:00", "2020-01-01T00:00:00")),
    TRUE
  )
  expect_identical(as.logical(y2019 != timespan("2019", "2020")), FALSE)
  expect_identical(as.logical(y2019 == as.timespan("2018")), FALSE)
  expect_identical(as.logical(y2019 != as.timespan("2018")), TRUE)
  expect_s3_class(y2019 == y2019, "partial_time_logical")
  expect_identical(by_field(y2019 == y2019), matrix(TRUE, 1, 6))
  expect_identical(by_field(y2019 != as.timespan("2018")), matrix(TRUE, 1, 6))
})

test_that("an end included and an end excluded are not the same end", {
  withr::local_options(parttime.assume_tz_offset = 0)
  t0 <- "2019-01-01T00:00:00"
  t1 <- "2019-06-01T00:00:00"
  half_open <- timespan(t0, t1)
  closed <- timespan(t0, t1, c(TRUE, TRUE))
  expect_identical(as.logical(half_open == closed), FALSE)
  # the last times, 31 May 23:59:59.999999 and 1 June 00:00, are in one year
  expect_identical(by_field(half_open == closed), matrix(c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE), 1))
  # an inclusive end of a year runs to the end of that year
  expect_identical(
    by_field(as.timespan("2019") == timespan("2019", "2020", c(TRUE, TRUE))),
    matrix(FALSE, 1, 6)
  )
  # a start excluded is a different start
  expect_identical(as.logical(half_open == timespan(t0, t1, c(FALSE, FALSE))), FALSE)
})

test_that("timespans equal at a field compare their bounds truncated to it", {
  withr::local_options(parttime.assume_tz_offset = 0)
  late_start <- timespan("2019-01-01T05:00:00", "2020-01-01T00:00:00")
  y2019 <- as.timespan("2019")
  expect_identical(by_field(late_start == y2019), matrix(c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE), 1))
  expect_identical(definitely(late_start == y2019, by = "day"), TRUE)
  expect_identical(possibly(late_start == y2019, by = "hour"), FALSE)
})

test_that("an unknown offset leaves equality undecided where it can move a bound", {
  withr::local_options(parttime.assume_tz_offset = NA)
  day <- as.timespan("2019-06-15")
  expect_identical(as.logical(day == day), NA)
  expect_identical(by_field(day == day), matrix(c(TRUE, TRUE, NA, NA, NA, NA), 1))
  expect_identical(definitely(day == day, by = "month"), TRUE)
  expect_identical(possibly(day == day, by = "sec"), TRUE)
  # far enough apart that no offset brings them together
  expect_identical(as.logical(day == as.timespan("2019-06-20")), FALSE)
  # a known offset on both sides decides it
  withr::local_options(parttime.assume_tz_offset = 0)
  expect_identical(as.logical(as.timespan("2019-06-15") == as.timespan("2019-06-15")), TRUE)
})

test_that("an open end equals only an open end on the same side", {
  withr::local_options(parttime.assume_tz_offset = 0)
  to_2020 <- timespan(NA, "2020")
  from_2019 <- timespan("2019", NA)
  expect_identical(as.logical(to_2020 == timespan(NA, "2020")), TRUE)
  expect_identical(as.logical(from_2019 == timespan("2019", NA)), TRUE)
  expect_identical(as.logical(from_2019 == timespan("2019", "9999")), FALSE)
  expect_identical(as.logical(to_2020 == timespan("0000", "2020")), FALSE)
  expect_identical(as.logical(to_2020 == from_2019), FALSE)
  expect_identical(by_field(from_2019 == timespan("2019", "2020")), matrix(FALSE, 1, 6))
})

test_that("a bound of unknown year is undecided unless a field both know differs", {
  withr::local_options(parttime.assume_tz_offset = 0)
  march <- as.timespan(parttime(NA, 3, 1))
  expect_identical(as.logical(march == march), NA)
  expect_identical(as.logical(march == as.timespan("2019-03-01")), NA)
  april <- as.timespan(parttime(NA, 4, 1))
  expect_identical(as.logical(march == april), FALSE)
  # by year they can be in the same year; from the month on they differ
  expect_identical(by_field(march == april), matrix(c(NA, FALSE, FALSE, FALSE, FALSE, FALSE), 1))
  # an unknown year is not an open end
  expect_identical(as.logical(timespan(parttime(NA, 3, 1), NA) == timespan(NA, NA) ), NA)
  expect_identical(as.logical(timespan(parttime(NA, 3, 1), "2020") == timespan(NA, "2020")), FALSE)
})

test_that("timespan equality recycles, handles no elements and missing values", {
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- as.timespan(c("2019", "2018", NA))
  expect_identical(as.logical(x == as.timespan("2019")), c(TRUE, FALSE, NA))
  expect_identical(as.logical(as.timespan("2019") != x), c(FALSE, TRUE, NA))
  expect_identical(as.logical(x == x), c(TRUE, TRUE, NA))
  expect_identical(unname(attr(x == x, "pttm_lgl")[3, ]), rep(NA, 7))
  expect_identical(as.logical(x[0] == x[0]), logical(0))
  expect_identical(as.logical(x[0] == x[1]), logical(0))
  expect_error(x[1:2] == x, "Can't recycle")
})

test_that("timespan equality refuses other types as the ordering operators do", {
  x <- as.timespan("2019")
  others <- list(
    parttime(2019), "2019", as.Date("2019-01-01"),
    as.POSIXct("2019-01-01", tz = "UTC"), NA, 2019
  )
  for (y in others) {
    for (op in c("==", "!=", "<")) {
      expect_error(do.call(op, list(x, y)), class = "parttime_undefined_op")
      expect_error(do.call(op, list(y, x)), class = "parttime_undefined_op")
    }
  }
})

test_that("unique(), duplicated(), match() and %in% compare timespan records", {
  withr::local_options(parttime.assume_tz_offset = 0)
  y2019 <- as.timespan("2019")
  same_interval <- timespan("2019-01-01T00:00:00", "2020-01-01T00:00:00")
  march <- as.timespan(parttime(NA, 3, 1))
  march_explicit <- timespan(parttime(NA, 3, 1), "9999-03-02")
  x <- c(y2019, as.timespan("2018"), y2019, as.timespan(NA), march, march_explicit,
         as.timespan(NA), same_interval)
  expect_identical(duplicated(x), c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_length(unique(x), 6L)
  expect_identical(x %in% x[c(2, 4)], c(FALSE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(match(x[c(2, 5, 6, 4)], x), c(2L, 5L, 6L, 4L))
  expect_identical(
    vctrs::vec_equal(x, x[c(1, 1, 1, 4, 5, 6, 7, 1)]),
    c(TRUE, FALSE, TRUE, NA, TRUE, TRUE, NA, FALSE)
  )
  expect_identical(vctrs::vec_equal(x[4], x[7], na_equal = TRUE), TRUE)
  # the same interval is `==` but not a duplicate
  expect_identical(as.logical(y2019 == same_interval), TRUE)
  expect_identical(duplicated(c(y2019, same_interval)), c(FALSE, FALSE))
  # an open end flagged by the cast is not the same record as an explicit end
  expect_identical(duplicated(c(march, march_explicit)), c(FALSE, FALSE))
  expect_identical(match(x[0], x), integer(0))
})

test_that("dplyr's distinct() and joins compare timespan records", {
  skip_if_not_installed("dplyr")
  withr::local_options(parttime.assume_tz_offset = 0)
  open_end <- timespan("2019", NA)
  unknown_year <- as.timespan(parttime(NA, 3, 1))
  keys <- c(
    as.timespan(c("2019", "2018")), open_end, as.timespan(NA), unknown_year,
    timespan(parttime(NA, 3, 1), "9999-03-02")
  )
  df <- data.frame(id = 1:7)
  df$span <- keys[c(1, 2, 1, 3, 4, 5, 6)]
  expect_identical(nrow(dplyr::distinct(df, span)), 6L)

  lookup <- data.frame(label = c("y2018", "y2019", "open", "missing", "march"))
  lookup$span <- keys[c(2, 1, 3, 4, 5)]
  left <- dplyr::left_join(df, lookup, by = "span")
  # missing keys match one another, as dplyr's na_matches = "na" does; the
  # explicit end in 9999 is not the open end of an unknown year
  expect_identical(left$id, 1:7)
  expect_identical(left$label, c("y2019", "y2018", "y2019", "open", "missing", "march", NA))
  inner <- dplyr::inner_join(df, lookup, by = "span")
  expect_identical(inner$id, 1:6)
  expect_identical(inner$label, c("y2019", "y2018", "y2019", "open", "missing", "march"))
  # equal intervals that are different records do not join
  same <- data.frame(span = timespan("2019-01-01T00:00:00", "2020-01-01T00:00:00"))
  expect_identical(nrow(dplyr::inner_join(same, lookup, by = "span")), 0L)
})

test_that("vctrs and arrange() order timespan records by start, then end", {
  skip_if_not_installed("dplyr")
  withr::local_options(parttime.assume_tz_offset = 0)
  x <- c(
    timespan("2019", "2021"),       # 1
    as.timespan(NA),                # 2
    timespan("2019", "2020"),       # 3
    timespan("2018-06", "2019"),    # 4
    timespan("2018", NA),           # 5
    as.timespan(parttime(NA, 3, 1)) # 6
  )
  # by the start's year, then its month, and so on, each with an unknown
  # field last (so "2018" follows "2018-06"), then by the end
  expected <- c(4L, 5L, 3L, 1L, 6L, 2L)
  expect_identical(vctrs::vec_order(x), expected)
  expect_identical(vctrs::vec_sort(x), x[expected])
  df <- data.frame(id = seq_along(x))
  df$span <- x
  expect_identical(dplyr::arrange(df, span)$id, expected)
})

test_that("is.unsorted() of timespans is the ordering error", {
  x <- as.timespan(c("2019", "2018"))
  for (strictly in c(FALSE, TRUE)) {
    expect_error(
      is.unsorted(x, strictly = strictly),
      "`is.unsorted()` cannot order timespans", fixed = TRUE
    )
    expect_error(is.unsorted(x, strictly = strictly), class = "parttime_timespan_unsupported")
  }
  # base answers these without comparing any two elements
  expect_identical(is.unsorted(x[1]), FALSE)
  expect_identical(is.unsorted(c(x, as.timespan(NA))), NA)
})

test_that("rank() of timespans is the ordering error", {
  x <- as.timespan(c("2019", "2018"))
  for (ties in c("average", "first", "last", "random", "max", "min")) {
    expect_error(rank(x, ties.method = ties), "cannot order timespans", class = "parttime_timespan_unsupported")
  }
})

# Random timespans with partial fields, unknown or odd offsets, open ends and
# either inclusivity, built unchecked so that empty spans occur too
random_parttime <- function(n) {
  pick <- function(values) sample(values, n, replace = TRUE)
  x <- parttime(
    year = pick(c(NA, 2018, 2019, 2019)),
    month = pick(c(NA, 1, 1, 2, 12)),
    day = pick(c(NA, 1, 1, 28)),
    hour = pick(c(NA, 0, 0, 23)),
    min = pick(c(NA, 0, 30)),
    sec = pick(c(NA, 0, 1)),
    tzhour = pick(c(NA, NA, 0, 14, -12, 5.5))
  )
  x[sample(n, n %/% 10)] <- NA
  x
}

random_timespan <- function(n) {
  new_timespan(
    random_parttime(n), random_parttime(n),
    cbind(sample(c(TRUE, FALSE), n, TRUE), sample(c(TRUE, FALSE), n, TRUE))
  )
}

# no FALSE at a field with TRUE or NA at a finer one
monotone <- function(cmp) {
  m <- attr(cmp, "pttm_lgl")[, c("year", "month", "day", "hour", "min", "sec"), drop = FALSE]
  false_before <- t(apply(!is.na(m) & !m, 1, cumsum)) > 0
  !apply(false_before & (is.na(m) | m), 1, any)
}

test_that("timespan equality is reflexive and monotone across fields", {
  withr::local_seed(20261222)
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- random_timespan(3000)
  y <- random_timespan(3000)
  self <- by_field(x == x)
  expect_identical(sum(!is.na(self) & !self), 0L)
  expect_identical(sum(!monotone(x == y)), 0L)
  expect_identical(sum(!monotone(x == x)), 0L)
  # `!=` is the negation of `==`, and `==` is symmetric
  expect_identical(attr(x != y, "pttm_lgl")[, -1], !attr(x == y, "pttm_lgl")[, -1])
  expect_identical(unname(attr(x == y, "pttm_lgl")), unname(attr(y == x, "pttm_lgl")))
})

test_that("an unknown offset at one bound does not make a timespan unequal to itself", {
  withr::local_options(parttime.assume_tz_offset = NA)
  x <- timespan(parttime(2018), parttime(2018, 1, tzhour = -12))
  # each start can be anywhere from 10:00 on 31 December 2017 to 12:00 on
  # 1 January 2018 in UTC, so the two can be in different years
  expect_identical(by_field(x == x), matrix(NA, 1, 6))
  # a second written at an unknown offset can be the same second at +12:00
  x <- timespan(parttime(2019, 1, 1, 0, 0, 0), parttime(2019, 1, 1, 0, 0, 1))
  y <- timespan(
    parttime(2018, 12, 31, 12, 0, 0, tzhour = 0),
    parttime(2018, 12, 31, 12, 0, 1, tzhour = 0)
  )
  expect_identical(by_field(x == y), matrix(NA, 1, 6))
})

test_that("an end before the start is read at the start at every field", {
  withr::local_options(parttime.assume_tz_offset = NA)
  # whatever its offset and month, the end of `b` is before its start, so `b`
  # is empty and ends where it starts, on 31 January
  a <- timespan(parttime(NA, 1, 1, 23, 0, 0), parttime(2019))
  b <- new_timespan(
    parttime(2019, 1, 31, 0, tzhour = 0),
    parttime(2019, NA, 1, 23, 0),
    cbind(TRUE, FALSE)
  )
  expect_identical(by_field(a == b), matrix(c(NA, NA, FALSE, FALSE, FALSE, FALSE), 1))
})

test_that("the record proxies of an empty timespan vector are empty", {
  z <- as.timespan("2019")[0]
  expect_identical(vctrs::vec_order(z), integer(0))
  expect_identical(vctrs::vec_sort(z), z)
  expect_identical(nrow(vctrs::vec_proxy_order(z)), 0L)
  expect_identical(ncol(vctrs::vec_proxy_order(z)), 17L)
  expect_identical(vctrs::vec_proxy_equal(z), character(0))
  expect_identical(mtfrm(z), character(0))
  expect_identical(unique(z), z)
  skip_if_not_installed("dplyr")
  df <- data.frame(id = integer(0))
  df$span <- z
  expect_identical(nrow(dplyr::arrange(df, span)), 0L)
  expect_identical(nrow(dplyr::count(df, span)), 0L)
})

test_that("every missing timespan is the same record, whatever its inclusivity", {
  nn <- c(
    as.timespan(NA), timespan(NA, NA, c(FALSE, FALSE)),
    c(as.timespan("2019"), NA)[2]
  )
  expect_identical(duplicated(nn), c(FALSE, TRUE, TRUE))
  expect_true(all(is.na(as.matrix(vctrs::vec_proxy_order(nn)))))
  skip_if_not_installed("dplyr")
  left <- data.frame(id = 1:3)
  left$span <- nn
  right <- data.frame(label = "missing")
  right$span <- nn[1]
  expect_identical(dplyr::left_join(left, right, by = "span")$label, rep("missing", 3))
})

test_that("an offset written -00:00 is the same record as Z", {
  z <- timespan("2019-01-01T00:00:00Z", "2020-01-01T00:00:00Z")
  minus <- timespan("2019-01-01T00:00:00-00:00", "2020-01-01T00:00:00-00:00")
  expect_identical(1 / vctrs::field(minus, "tmspn_arr")[1, "tzhour", "lb"], -Inf)
  expect_identical(as.logical(z == minus), TRUE)
  expect_identical(duplicated(c(z, minus)), c(FALSE, TRUE))
  expect_identical(match(minus, z), 1L)
  expect_identical(vctrs::vec_order(c(minus, z, minus)), 1:3)
})
