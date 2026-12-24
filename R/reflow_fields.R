#' Reflow potentially invalid time components to adjacent fields
#'
#' @description
#' A field outside its range is carried into the fields above it: 90 seconds
#' become one minute and 30 seconds, hour -1 is 23:00 of the day before, and
#' day 70 of January is the 11th of March.  A fraction of a day, of an hour or
#' of a minute is passed down to the field below.
#'
#' @details
#' A day is carried by counting days, so a carry of any length is exact, in
#' either direction, across leap years and across the year 0.  Months are
#' brought into range first, and the day is counted from the first of that
#' month: month 2 with day 31 is the 3rd of March (the 2nd in a leap year).
#'
#' An unknown field takes what is carried into it and stays unknown.  Nothing
#' is carried on from it, and every known field keeps its own remainder: 30
#' hours past 10:00 of an unknown day is 16:00 of an unknown day.
#'
#' A day can only be carried into a month that is known:
#'
#' * With the month unknown, a day from 1 to 31 is left as it is, and any other
#'   day becomes unknown.
#' * With the month known and the year unknown, a day that the month holds in
#'   some year is left as it is, such as the 29th of February.  Any other day
#'   is carried, and the month and the day are kept where they come out the
#'   same in every year: the 32nd of December is the 1st of January, while the
#'   30th of February is the 1st or the 2nd of March, so its day becomes
#'   unknown.
#'
#' No field, and no count of days from 1970-01-01, may be larger than `2^52`
#' (about 4.5e15) in size: R's `%/%` and `%%` are exact up to there.  A larger
#' or an infinite value is an error, as is a year or a month with a fraction.
#' With `days` given, the fields are held to that size, and the count of days
#' and a fraction in the year or the month are not checked.
#'
#' @param fmat the field matrix of a `partial_time`, or the difference of two
#'   such matrices: a numeric matrix with a column for each of `year`, `month`,
#'   `day`, `hour`, `min` and `sec`.  Any other column, such as `tzhour`, is
#'   returned as it is.
#' @param days a logical indicating whether year and month should be consolidated
#'   into total days. If an integer is provided, days should represent the
#'   "leap-time" to add on top of non-leap conversion.
#'
#' @return a fields matrix with appropriately ranged time components
#'
#' @examples
#'
#' # the difference of the fields of two values (when you only care about days
#' # of change)
#'
#' x <- as.parttime("2019-06-23 04:33:21.123")
#' y <- as.parttime("2018-02-08 12:59:28.987")
#'
#' diff_fields <- vctrs::field(x, "pttm_mat") - vctrs::field(y, "pttm_mat")
#'
#' parttime:::reflow_fields(diff_fields)
#'
#' # if we want to assume 0.25 leap days per year
#' parttime:::reflow_fields(diff_fields, days = TRUE)
#'
#' # if we want to assert that there were no leap days
#' parttime:::reflow_fields(diff_fields, days = 0)
#'
reflow_fields <- function(fmat, days) {
  assert_carriable(fmat[, c("year", "month", "day", "hour", "min", "sec")])

  # account for leap day (1/4 of a day per year) prior to reflowing
  if (!missing(days) && isTRUE(days))
    fmat[, "hour"] <- fmat[, "hour"] + fmat[, "year"] * 6

  # flow decimal places down to subsequent fields
  day <- floor_divmod(fmat[, "day"], 1)
  fmat[, "hour"] <- fmat[, "hour"] + known_or_zero(day$remainder) * 24
  fmat[, "day"] <- day$quotient
  hour <- floor_divmod(fmat[, "hour"], 1)
  fmat[, "min"] <- fmat[, "min"] + known_or_zero(hour$remainder) * 60
  fmat[, "hour"] <- hour$quotient
  min <- floor_divmod(fmat[, "min"], 1)
  fmat[, "sec"] <- fmat[, "sec"] + known_or_zero(min$remainder) * 60
  fmat[, "min"] <- min$quotient

  # flow overflow back up to parent fields
  sec <- floor_divmod(fmat[, "sec"], 60)
  fmat[, "min"] <- fmat[, "min"] + known_or_zero(sec$quotient)
  fmat[, "sec"] <- sec$remainder
  fmat[, "hour"] <- fmat[, "hour"] + known_or_zero(fmat[, "min"] %/% 60)
  fmat[, "min"] <- fmat[, "min"] %% 60
  fmat[, "day"] <- fmat[, "day"] + known_or_zero(fmat[, "hour"] %/% 24)
  fmat[, "hour"] <- fmat[, "hour"] %% 24

  if (!missing(days)) {
    # if consolidating down to days, flatten years and months

    fmat[, "year"] <- fmat[, "year"] + (fmat[, "month"] - 1) %/% 12
    fmat[, "month"] <- (fmat[, "month"] - 1) %% 12 + 1

    y_m_na <- is.na(fmat[, "year"]) | is.na(fmat[, "month"])

    fmat[!y_m_na, "day"] <- fmat[!y_m_na, "day"] +
      ifelse(is.numeric(days), days, 0) +
      fmat[!y_m_na, "year"] * 365 +
      c(0, cumsum(lubridate::days_in_month(1:11)))[fmat[!y_m_na, "month"]]

    fmat[, c("year", "month")] <- NA
  } else {
    # otherwise continue to reflow into years and months
    fmat <- reflow_date(fmat)
  }

  fmat
}


# The floor quotient of `x` by `m` and its remainder in [0, m), taken
# together so that `quotient * m + remainder` is `x`.  R's `%/%` and `%%` are
# each correct alone, but `%%` is computed in long double where the platform
# has one: for a tiny negative `x`, `x %/% 60` is -1 everywhere while `x %% 60`
# is 60 on x86 Linux and 0 on macOS (arm64), so the pair loses a minute there.
# A remainder that rounds to `m` is carried into the quotient.
floor_divmod <- function(x, m) {
  quotient <- floor(x / m)
  remainder <- x - quotient * m
  up <- which(remainder >= m)
  quotient[up] <- quotient[up] + 1
  remainder[up] <- remainder[up] - m
  down <- which(remainder < 0)
  quotient[down] <- quotient[down] - 1
  remainder[down] <- remainder[down] + m
  list(quotient = quotient, remainder = remainder)
}



# What a field passes to the one beside it: nothing when it is unknown
known_or_zero <- function(x) {
  x[is.na(x)] <- 0
  x
}



# R's `%/%` and `%%` are exact for a quotient up to 1 / .Machine$double.eps
reflow_limit <- 2^52

assert_carriable <- function(x) {
  if (any(abs(x) > reflow_limit, na.rm = TRUE)) {
    stop(
      "A date or time field, or the count of days from 1970-01-01 that it ",
      "leads to, is infinite or beyond 2^52 (about 4.5e15), which is too large ",
      "to carry over exactly."
    )
  }
}



# Carry the months into the year and the day into the month and the year.
# The time of day is in range by now.
reflow_date <- function(fmat) {
  if (any(fmat[, c("year", "month")] %% 1 != 0, na.rm = TRUE)) {
    stop("A year or a month with a fraction cannot be carried over.")
  }

  fmat[, "year"] <- fmat[, "year"] + known_or_zero((fmat[, "month"] - 1) %/% 12)
  fmat[, "month"] <- (fmat[, "month"] - 1) %% 12 + 1

  year <- fmat[, "year"]
  month <- fmat[, "month"]
  day <- fmat[, "day"]

  # year and month known: count the day from the first of the month
  dated <- which(!is.na(year) & !is.na(month) & !is.na(day))
  first <- civil_to_days(year[dated], month[dated])
  assert_carriable(first)
  fmat[dated, c("year", "month", "day")] <- days_to_civil(first + day[dated] - 1)

  # year unknown: only a day that the month holds in no year is carried
  longest <- month_days(cbind(year = rep(2000, length(month)), month = month))
  any_year <- which(is.na(year) & !is.na(month) & (day < 1 | day > longest))
  fmat[any_year, c("month", "day")] <-
    carry_day_any_year(month[any_year], day[any_year])

  # month unknown: there is no month to count from
  fmat[which(is.na(month) & (day < 1 | day > 31)), "day"] <- NA

  fmat
}



# Where day `day` of `month` falls when the year is unknown: the month and the
# day that every year agrees on, and NA for one that depends on the year.  The
# leap years repeat every 400 years, so one such cycle holds every case.
carry_day_any_year <- function(month, day) {
  # unnamed: the row names of a field matrix, and so these names, are NA for
  # an unnamed value, which a data frame refuses
  given <- data.frame(month = unname(month), day = unname(day))
  cases <- vctrs::vec_unique(given)
  cycle <- 2000:2399

  civil <- days_to_civil(
    civil_to_days(rep(cycle, nrow(cases)), rep(cases$month, each = length(cycle))) +
      rep(cases$day, each = length(cycle)) - 1
  )
  agreed <- cbind(
    month = agreed_in_columns(matrix(civil[, "month"], nrow = length(cycle))),
    day = agreed_in_columns(matrix(civil[, "day"], nrow = length(cycle)))
  )
  agreed[vctrs::vec_match(given, cases), , drop = FALSE]
}



# The value of each column of `x` where its rows all agree, and NA elsewhere
agreed_in_columns <- function(x) {
  differ <- colSums(x != x[rep(1, nrow(x)), , drop = FALSE]) > 0
  ifelse(differ, NA, x[1, ])
}



# Days from 1970-01-01 to the first of `month` (1 to 12) of `year`, in the
# proleptic Gregorian calendar with a year 0.  This and days_to_civil() are the
# `days_from_civil` and `civil_from_days` algorithms of Howard Hinnant's
# "chrono-Compatible Low-Level Date Algorithms": the year is counted from
# March, so that a leap day comes last, in eras of 400 years (146097 days).
civil_to_days <- function(year, month) {
  year <- year - (month <= 2)
  era <- year %/% 400
  year_of_era <- year - era * 400
  day_of_year <- (153 * (month + ifelse(month > 2, -3, 9)) + 2) %/% 5

  era * 146097 + year_of_era * 365 + year_of_era %/% 4 - year_of_era %/% 100 +
    day_of_year - 719468
}



# The year, month and day at `count` days from 1970-01-01
days_to_civil <- function(count) {
  assert_carriable(count)

  count <- count + 719468
  era <- count %/% 146097
  day_of_era <- count - era * 146097
  year_of_era <- (
    day_of_era - day_of_era %/% 1460 + day_of_era %/% 36524 - day_of_era %/% 146096
  ) %/% 365
  day_of_year <- day_of_era -
    (365 * year_of_era + year_of_era %/% 4 - year_of_era %/% 100)
  month <- (5 * day_of_year + 2) %/% 153
  day <- day_of_year - (153 * month + 2) %/% 5 + 1
  month <- month + ifelse(month < 10, 3, -9)

  cbind(year = year_of_era + era * 400 + (month <= 2), month = month, day = day)
}



# The days in each month of the matrix `x` (columns `year` and `month`), with
# the month taken modulo 12; February of an unknown year may be in a leap year
# and so has 29.
month_days <- function(x) {
  leap <- is.na(x[, "year"]) | lubridate::leap_year(x[, "year"])
  unname(
    ifelse(leap & x[, "month"] %% 12 == 2, 1, 0) +
      lubridate::days_in_month((x[, "month"] - 1) %% 12 + 1)
  )
}
