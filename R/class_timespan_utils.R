cols <- function(x, dim, ...) {
  which(dimnames(x)[[dim]] %in% c(...))
}



complete_timespan <- function(x) {
  vctrs::field(x, "tmspn_arr")[, , "lb"] <- impute_time_min(
    extract(vctrs::field(x, "tmspn_arr"), , , "lb", drop = 3),
    tz = "+1400"
  )

  # an upper bound with no known field has no end, where one with a known
  # field ends as early as its unknown fields allow
  dt <- !dimnames(vctrs::field(x, "tmspn_arr"))[[2]] %in% c("tzhour", "inclusive")
  endless <- apply(is.na(vctrs::field(x, "tmspn_arr")[, dt, "ub", drop = FALSE]), 1, all)
  if (any(endless)) {
    vctrs::field(x, "tmspn_arr")[endless, , "ub"] <- impute_time_max(
      extract(vctrs::field(x, "tmspn_arr"), endless, , "ub", drop = 3),
      tz = "-1200"
    )
  }

  # an inclusive upper bound known to the second is the latest time itself;
  # any other is stepped on to the first time after it, which is exclusive
  inc <- vctrs::field(x, "tmspn_arr")[, "inclusive", "ub"] == 1
  stepped <- inc & is.na(vctrs::field(x, "tmspn_arr")[, "sec", "ub"])

  vctrs::field(x, "tmspn_arr")[inc, , "ub"] <- impute_time_min(
    minimally_increment(extract(vctrs::field(x, "tmspn_arr"), inc, , "ub", drop = 3)),
    tz = "-1200"
  )

  vctrs::field(x, "tmspn_arr")[!inc, , "ub"] <- impute_time_min(
    extract(vctrs::field(x, "tmspn_arr"), !inc, , "ub", drop = 3),
    tz = "-1200"
  )

  vctrs::field(x, "tmspn_arr")[stepped, "inclusive", "ub"] <- 0

  x
}
