# Extracted from test_comp_ops_unknown_components.R:322

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "parttime", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
comparison_ops <- c("<", "<=", ">", ">=", "==", "!=")
pt <- function(x) {
  cdisc <- grepl("--|T-", x)
  out <- as.parttime(rep(NA_character_, length(x)))
  out[!cdisc] <- as.parttime(x[!cdisc])
  out[cdisc] <- suppressWarnings(as.parttime(x[cdisc], format = parse_cdisc_datetime))
  out
}
compare_as_logical <- function(op, x, y) {
  as.logical(do.call(op, list(x, y)))
}
with_assumed_offset <- rbind(
  # complete values
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-13T10:30:15", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-13T10:30:16", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T10:30:16", y = "2015-04-13T10:30:15", lt = FALSE, le = FALSE, gt = TRUE, ge = TRUE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T10:30:15", y = "2016-04-13T10:30:15", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  # fields unknown at the end: a year is every time from its first midnight up
  # to, not including, the next year's
  data.frame(x = "2015", y = "2015", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015", y = "2016", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015", y = "2015-04-13", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04", y = "2015-05-13", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015", y = "2016-01-01T00:00:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  # the first second of 2015 is in 2015, so it can equal it but not follow it
  data.frame(x = "2015-01-01T00:00:00", y = "2015", lt = NA, le = TRUE, gt = FALSE, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015", y = "2015-01-01T00:00:00", lt = FALSE, le = NA, gt = NA, ge = TRUE, eq = NA, ne = NA),
  # unknown year: 13 April of any year from 0000 to 9999
  data.frame(x = "--04-13", y = "1900-05-13", lt = NA, le = NA, gt = NA, ge = NA, eq = FALSE, ne = TRUE),
  data.frame(x = "--04-13", y = "2015-04-14", lt = NA, le = NA, gt = NA, ge = NA, eq = FALSE, ne = TRUE),
  data.frame(x = "--04-13", y = "2015-04-13", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "--04-13", y = "--04-13", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  # unknown month between a known year and day: the 13th of a month of 2015,
  # no earlier than 13 January and over before 14 December
  data.frame(x = "2015---13", y = "2015-12-14", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015---13", y = "2015-12-13", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015---13", y = "2015-06-20", lt = NA, le = NA, gt = NA, ge = NA, eq = FALSE, ne = TRUE),
  data.frame(x = "2015---13", y = "2015-01-12", lt = FALSE, le = FALSE, gt = TRUE, ge = TRUE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015---13", y = "2016-01-01", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015---13", y = "2015---13", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  # unknown month and day with a known hour: over before 04:00 on 31 December
  data.frame(x = "2020----T03", y = "2020-12-31T04", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  # unknown hour with a known minute: half past an hour, over before 23:31
  data.frame(x = "2015-04-13T-:30", y = "2015-04-13T23:31", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T-:30", y = "2015-04-13T23:30", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04-13T-:30", y = "2015-04-13T10:31", lt = NA, le = NA, gt = NA, ge = NA, eq = FALSE, ne = TRUE),
  # unknown hour with the second known: 23:30:15 is the latest it can be and
  # 00:30:15 the earliest, and it can be either
  data.frame(x = "2015-04-13T-:30:15", y = "2015-04-13T23:30:15", lt = NA, le = TRUE, gt = FALSE, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04-13T-:30:15", y = "2015-04-13T00:30:15", lt = FALSE, le = NA, gt = NA, ge = TRUE, eq = NA, ne = NA),
  # unknown date with a known time
  data.frame(x = "-----T07:15", y = "2015-04-13T07:16", lt = NA, le = NA, gt = NA, ge = NA, eq = FALSE, ne = TRUE),
  data.frame(x = "-----T07:15", y = "2015-04-13T07:15", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  # recorded offsets: 10:30+02:00 is 08:30Z, 10:30-05:00 is 15:30Z,
  # 10:30+05:30 is 05:00Z, 10:30+05:45 is 04:45Z, and 22:00-03:30 is 01:30Z
  # the next day
  data.frame(x = "2015-04-13T10:30:00+02:00", y = "2015-04-13T08:30:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  data.frame(x = "2015-04-13T10:30:00+02:00", y = "2015-04-13T12:00:00+00:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T10:30:00+02:00", y = "2015-04-13T10:30:00-05:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T10:30:00+05:30", y = "2015-04-13T10:30:00+05:45", lt = FALSE, le = FALSE, gt = TRUE, ge = TRUE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T22:00:00-03:30", y = "2015-04-14T01:30:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  # an offset that takes a time back across the first of a month lands in a
  # month of another length: 05:00+14:00 on 1 October is 15:00Z on 30
  # September, 00:30+05:45 on 1 March is 18:45Z on the last of February, and
  # 00:30+14:00 on 1 January is 10:30Z on 31 December
  data.frame(x = "2015-10-01T05:00:00+14:00", y = "2015-09-30T15:00:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  data.frame(x = "2015-10-01T05:00:00+14:00", y = "2015-09-30T16:00:00+00:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-10-01T05:00:00+14:00", y = "2015-09-30T14:59:59+00:00", lt = FALSE, le = FALSE, gt = TRUE, ge = TRUE, eq = FALSE, ne = TRUE),
  data.frame(x = "2016-03-01T00:30:00+05:45", y = "2016-02-29T18:45:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  data.frame(x = "2015-03-01T00:30:00+05:45", y = "2015-02-28T18:45:01+00:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-01-01T00:30:00+14:00", y = "2014-12-31T10:30:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  # and forward across the last: 23:30-12:00 on 31 December is 11:30Z on 1
  # January, and 20:30-03:30 on 30 April is midnight on 1 May
  data.frame(x = "2015-12-31T23:30:00-12:00", y = "2016-01-01T11:30:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE),
  data.frame(x = "2015-04-30T20:30:00-03:30", y = "2015-05-01T00:00:00+00:00", lt = FALSE, le = TRUE, gt = FALSE, ge = TRUE, eq = TRUE, ne = FALSE)
)
with_unknown_offset <- rbind(
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-13T10:30:15", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-16T10:30:15", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13", y = "2015-04-14", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04-13", y = "2015-04-16", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2019-02", y = "2019-01", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2019-04", y = "2019-01", lt = FALSE, le = FALSE, gt = TRUE, ge = TRUE, eq = FALSE, ne = TRUE),
  data.frame(x = "--04-13", y = "2015-04-14", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA),
  # against a recorded offset: 10:30:15 is no later than 22:30:15Z, at -12:00,
  # and no earlier than 20:30:15Z the day before, at +14:00
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-13T22:30:15+00:00", lt = NA, le = TRUE, gt = FALSE, ge = NA, eq = NA, ne = NA),
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-13T22:30:16+00:00", lt = TRUE, le = TRUE, gt = FALSE, ge = FALSE, eq = FALSE, ne = TRUE),
  data.frame(x = "2015-04-13T10:30:15", y = "2015-04-12T20:30:15+00:00", lt = FALSE, le = NA, gt = NA, ge = TRUE, eq = NA, ne = NA),
  # 10:00:00 is anywhere from 20:00Z the day before to 22:00Z, and 10:30+02:00
  # is 08:30Z, inside that
  data.frame(x = "2015-04-13T10:00:00", y = "2015-04-13T10:30:00+02:00", lt = NA, le = NA, gt = NA, ge = NA, eq = NA, ne = NA)
)
expect_comparisons <- function(cases, x = pt(cases$x), y = pt(cases$y)) {
  answers <- as.matrix(cases[, c("lt", "le", "gt", "ge", "eq", "ne")])
  dimnames(answers) <- NULL

  # one pair at a time
  for (i in seq_len(nrow(cases))) {
    info <- paste(cases$x[i], "against", cases$y[i])

    got <- vapply(comparison_ops, compare_as_logical, logical(1), x = x[i], y = y[i])
    expect_identical(unname(got), answers[i, ], info = info)
  }

  # all pairs at once, and resolved: definitely() is TRUE only for an answer
  # of TRUE, possibly() for any answer but FALSE
  for (j in seq_along(comparison_ops)) {
    got <- do.call(comparison_ops[j], list(x, y))
    info <- comparison_ops[j]

    expect_identical(as.logical(got), answers[, j], info = info)
    expect_identical(definitely(got), answers[, j] %in% TRUE, info = info)
    expect_identical(possibly(got), !answers[, j] %in% FALSE, info = info)
  }
}

# test -------------------------------------------------------------------------
withr::local_options(parttime.assume_tz_offset = 0)
none <- as.parttime(character(0))
for (op in comparison_ops) {
    got <- do.call(op, list(none, none))
    expect_identical(as.logical(got), logical(0), info = op)
    expect_identical(definitely(got), logical(0), info = op)
    expect_identical(possibly(got), logical(0), info = op)
  }
