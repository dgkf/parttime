# The field matrix of an imputation time, with its offset unknown, so that an
# unknown offset in a bound is completed with the `tz` it is given and not with
# an offset of the time's own.
without_offset <- function(time) {
  time <- vctrs::field(time, "pttm_mat")
  time[, "tzhour"] <- NA
  time
}



# Fill open-ended bound rows (those with no known date or time field) with a
# single-row template `bound` and UTC offset `tz_hours`.
fill_open_bounds <- function(m, bound, tz_hours) {
  dt <- datetime_parts[datetime_parts != "tzhour"]
  open <- rowSums(!is.na(m[, dt, drop = FALSE])) == 0L
  if (any(open)) {
    bound[, "tzhour"] <- tz_hours
    m[open, datetime_parts] <- bound[rep(1L, sum(open)), datetime_parts, drop = FALSE]
  }
  m
}



complete_timespan <- function(x) {
  earliest <- without_offset(time_min())

  vctrs::field(x, "tmspn_arr")[, , "lb"] <- impute_time(
    fill_open_bounds(
      extract(vctrs::field(x, "tmspn_arr"), , , "lb", drop = 3),
      earliest,
      14
    ),
    time = earliest,
    tz = "+1400"
  )

  # an upper bound with no known field has no end, where one with a known
  # field ends as early as its unknown fields allow
  dt <- !dimnames(vctrs::field(x, "tmspn_arr"))[[2]] %in% c("tzhour", "inclusive")
  endless <- apply(is.na(vctrs::field(x, "tmspn_arr")[, dt, "ub", drop = FALSE]), 1, all)
  if (any(endless)) {
    vctrs::field(x, "tmspn_arr")[endless, , "ub"] <- fill_open_bounds(
      extract(vctrs::field(x, "tmspn_arr"), endless, , "ub", drop = 3),
      without_offset(time_max()),
      -12
    )
  }

  # an inclusive upper bound known to the second is the latest time itself;
  # any other is stepped on to the first time after it, which is exclusive
  inc <- vctrs::field(x, "tmspn_arr")[, "inclusive", "ub"] == 1
  stepped <- inc & is.na(vctrs::field(x, "tmspn_arr")[, "sec", "ub"])

  vctrs::field(x, "tmspn_arr")[inc, , "ub"] <- impute_time(
    minimally_increment(extract(vctrs::field(x, "tmspn_arr"), inc, , "ub", drop = 3)),
    time = earliest,
    tz = "-1200"
  )

  vctrs::field(x, "tmspn_arr")[!inc, , "ub"] <- impute_time(
    extract(vctrs::field(x, "tmspn_arr"), !inc, , "ub", drop = 3),
    time = earliest,
    tz = "-1200"
  )

  vctrs::field(x, "tmspn_arr")[stepped, "inclusive", "ub"] <- 0

  x
}
