# Bounds on the time an imputation gives: `not_before` for the earliest and
# `not_after` for the latest.  A bound never changes a known field: the result
# is the earliest (latest) time that every known field allows and that is not
# before (after) the bound, and where no such time exists the bound is set
# aside.

# The six date and time fields, coarsest first
clock_fields <- c("year", "month", "day", "hour", "min", "sec")



#' Read a bound given to an imputation
#'
#' @param bound `NULL`, or a `POSIXct`, `POSIXlt`, `Date` or `partial_time`
#'   vector whose every value that is not missing is known to the second, or a
#'   vector of `NA`
#' @param name the name of the argument, for the error
#' @param n the length of the values imputed, which the bound is recycled to
#' @param end whether a `Date` stands for the last second of its day
#' @return `NULL` for no bound, or a field matrix of `n` rows; a row of `NA` is
#'   no bound.  The offset is `NA` for a clock time, such as a `Date`, which is
#'   read at the offset of the value it bounds.
#' @noRd
read_bound <- function(bound, name, n, end = FALSE) {
  if (is.null(bound)) return(NULL)
  if ((inherits(bound, "Date") || inherits(bound, "POSIXt")) &&
      any(is.infinite(as.numeric(bound)))) {
    stop_bad_bound(name, paste0("element ", which(is.infinite(as.numeric(bound)))[[1L]], " is not finite"))
  }

  fields <- if (inherits(bound, "Date")) {
    days <- as.numeric(bound)
    ymd <- days_to_civil(ifelse(is.na(days), 0, days))
    m <- field_matrix_of(
      ymd[, "year"], ymd[, "month"], ymd[, "day"],
      if (end) 23 else 0, if (end) 59 else 0, if (end) 59 else 0, NA
    )
    m[is.na(days), ] <- NA
    m
  } else if (inherits(bound, "POSIXt")) {
    vctrs::field(as.parttime(bound), "pttm_mat")
  } else if (is_partial_time(bound)) {
    vctrs::field(bound, "pttm_mat")
  } else if (is.logical(bound) && !is.object(bound) && all(is.na(bound))) {
    matrix(NA_real_, length(bound), length(datetime_parts),
           dimnames = list(NULL, datetime_parts))
  } else {
    stop_bad_bound(name, paste("it is", class(bound)[[1L]]))
  }

  given <- rowSums(!is.na(fields[, clock_fields, drop = FALSE])) > 0L
  partial <- given & rowSums(is.na(fields[, clock_fields, drop = FALSE])) > 0L
  if (any(partial)) {
    stop_bad_bound(name, paste0("element ", which(partial)[[1L]], " is not known to the second"))
  }

  rownames(fields) <- NULL
  tryCatch(
    vctrs::vec_recycle(fields, n),
    vctrs_error_incompatible_size = function(e) {
      stop_bad_bound(name, paste0(
        "it has ", nrow(fields), " values for ", n, " to impute"
      ))
    }
  )
}

stop_bad_bound <- function(name, why) {
  stop(errorCondition(
    paste0(
      "`", name, "` must be a POSIXct, a Date or a partial_time known to the ",
      "second, of length one or the length of `x`, or NA; ", why, "."
    ),
    class = c("parttime_invalid_argument", "parttime_error")
  ))
}



# The rows of a complete field matrix `bound` read at offset `offset` (hours):
# a bound with a known offset is a time, moved to that offset; one without is a
# clock time, read as it is.  An unknown `offset` reads a time in UTC.
bound_at_offset <- function(bound, offset) {
  offset <- offset %|NA|% 0
  timed <- !is.na(bound[, "tzhour"])
  if (any(timed)) {
    moved <- bound[timed, , drop = FALSE]
    # shift_to_utc() takes the offset away, so taking (offset of the bound -
    # the offset wanted) away moves the clock to the offset wanted
    moved[, "tzhour"] <- moved[, "tzhour"] - offset[timed]
    bound[timed, ] <- shift_to_utc(moved)
  }
  bound[, "tzhour"] <- offset
  bound
}



# The earliest ("after") or latest ("before") clock time, as six fields, that
# has every field `known` has (NA where unknown) and is not before (after)
# `bound`, six complete fields; NULL where there is none.  Times compare field
# by field, so the search keeps the longest run of leading fields equal to
# the bound and then takes the nearest value of the next field that a valid
# date can follow.
nearest_consistent <- function(known, bound, direction) {
  after <- identical(direction, "after")
  for (k in rev(seq_len(7L))) {
    prefix <- seq_len(k - 1L)
    if (any(!is.na(known[prefix]) & known[prefix] != bound[prefix])) next
    candidate <- known
    candidate[prefix] <- bound[prefix]

    # every field equal to the bound's where known: the bound itself, a real
    # clock time (read_bound())
    if (k == 7L) return(candidate)

    for (v in field_steps(known[k], bound[k], clock_fields[[k]], after)) {
      candidate[k] <- v
      filled <- fill_clock(candidate, k + 1L, after)
      if (!is.null(filled)) return(filled)
    }
  }
  NULL
}

# The values of field `field` past `from` to try, nearest first: the known
# value if it is past, else each whole value past it within the field's range.
# An unknown second is never tried here: where every field before it is the
# bound's, nearest_consistent() takes the bound itself.
field_steps <- function(known, from, field, after) {
  if (!is.na(known)) {
    past <- if (after) known > from else known < from
    return(if (past) known else numeric(0))
  }
  range <- switch(
    field,
    year = if (after) c(1, 8) else c(-1, -8),
    month = c(1, 12), day = c(1, 31), hour = c(0, 23), min = c(0, 59)
  )
  if (field == "year") return(from + seq(range[[1L]], range[[2L]]))
  if (after) {
    start <- floor(from) + 1
    if (start > range[[2L]]) numeric(0) else seq(start, range[[2L]])
  } else {
    start <- ceiling(from) - 1
    if (start < range[[1L]]) numeric(0) else seq(start, range[[1L]])
  }
}

# `x` with its unknown fields from `from` on at their least ("after") or
# greatest, or NULL when that leaves no valid date
fill_clock <- function(x, from, after) {
  idx <- seq.int(from, length.out = max(0L, 7L - from))
  for (i in idx) {
    if (!is.na(x[i])) next
    x[i] <- switch(
      clock_fields[[i]],
      year = NA_real_,
      month = if (after) 1 else 12,
      day = if (after) 1 else month_days(cbind(year = x[1], month = x[2])),
      hour = if (after) 0 else 23,
      min = if (after) 0 else 59,
      sec = if (after) 0 else 59
    )
  }
  if (valid_clock(x)) x else NULL
}

# whether six fields name a real clock time
valid_clock <- function(x) {
  !anyNA(x) && x[2] >= 1 && x[2] <= 12 && x[3] >= 1 &&
    x[3] <= month_days(cbind(year = x[1], month = x[2]))
}



#' Apply the bounds of an imputation to its plain result
#'
#' Bounds are read at each value's offset (bound_at_offset()).  A value whose
#' year is known and whose known fields have no unknown one before them (an
#' interval, see is_interval()) is handled for all values at once; the rest,
#' an unknown year or an unknown field before a known one, are searched for
#' one by one, once for each distinct value and bound.
#'
#' @param result the plain imputation, a `partial_time`
#' @param recorded the field matrix of the values before imputation
#' @param lower,upper the bounds at each value's offset (local_bounds()), as
#'   six clock fields with a row of `NA` for no bound, or `NULL`
#' @param res as for impute_time(): fields after it that were unknown stay so
#' @param mode `"min"`, `"max"` or `"mid"`
#' @return `result` with the bounded or middle times written in, and the
#'   attribute `year_from_bound`, whether a bound gave each value its year
#' @noRd
impute_bounded <- function(result, recorded, lower, upper, res, mode) {
  from_bound <- rep(FALSE, length(result))
  rows <- which(!is.na(result))
  if (!length(rows) || (mode != "mid" && is.null(lower) && is.null(upper))) {
    return(structure(result, year_from_bound = from_bound))
  }
  known <- recorded[rows, clock_fields, drop = FALSE]
  lower <- bound_rows(lower, rows)
  upper <- bound_rows(upper, rows)

  found <- switch(
    mode,
    min = bound_one(known, lower, "after"),
    max = bound_one(known, upper, "before"),
    mid = middle_within(known, lower, upper)
  )

  out <- vctrs::field(result, "pttm_mat")
  write <- !is.na(found$time[, "year"])
  times <- found$time[write, , drop = FALSE]
  last <- if (is.null(res)) length(clock_fields) else min(resolution_field(res), length(clock_fields))
  times[col(times) > last & is.na(known[write, , drop = FALSE])] <- NA
  out[rows[write], clock_fields] <- times
  vctrs::field(result, "pttm_mat") <- out
  from_bound[rows] <- found$year_from_bound
  structure(result, year_from_bound = from_bound)
}

# The rows `rows` of a bound matrix, or a matrix of NA where there is no bound
bound_rows <- function(bound, rows) {
  if (is.null(bound)) {
    return(matrix(NA_real_, length(rows), length(clock_fields), dimnames = list(NULL, clock_fields)))
  }
  bound[rows, clock_fields, drop = FALSE]
}

#' Read bounds at the offset of each value
#'
#' @param bound a bound from read_bound(), or `NULL`
#' @param recorded the field matrix of the values imputed
#' @param zones the `tz` of the imputation, from impute_zones()
#' @return `NULL`, or `bound` with each row read at the offset of its value:
#'   its own, else that of `tz`.  A value given a zone reads a bound with an
#'   offset on the clock of the zone at the bound's instant.
#' @noRd
local_bounds <- function(bound, recorded, zones) {
  if (is.null(bound)) return(NULL)
  offset <- recorded[, "tzhour"]
  zone <- zones$zone
  zone[!is.na(offset)] <- NA
  offset[is.na(offset)] <- zones$minutes[is.na(offset)] / 60
  given <- !is.na(bound[, "year"])
  plain <- given & is.na(zone)
  bound[plain, ] <- bound_at_offset(bound[plain, , drop = FALSE], offset[plain])

  # the instant of a bound with an offset read on a zone's clock, by which
  # bounds are put in order (ordered_bounds())
  instant <- rep(NA_real_, nrow(bound))
  timed <- given & !is.na(zone) & !is.na(bound[, "tzhour"])
  instant[timed] <- clock_seconds(bound[timed, clock_fields, drop = FALSE]) - bound[timed, "tzhour"] * 3600
  for (z in unique(zone[timed])) {
    i <- which(timed & zone == z)
    bound[i, clock_fields] <- zone_clock(bound[i, , drop = FALSE], z)
  }
  structure(bound, instant = instant)
}

# The bounds `lower` and `upper` of each value, read at its offset
# (local_bounds()), checked to be in order: a `not_before` later than its
# `not_after` is an error.  Bounds read on a zone's clock are compared as the
# instants they are; where a zone shows both twice, as it puts its clocks
# back, the later instant may read the earlier clock, and the two clock times
# are then swapped, so that the value is imputed between them.
ordered_bounds <- function(lower, upper) {
  if (is.null(lower) || is.null(upper)) return(list(lower = lower, upper = upper))
  clock_later <- clock_seconds(lower) > clock_seconds(upper)
  instants <- !is.na(attr(lower, "instant")) & !is.na(attr(upper, "instant"))
  later <- ifelse(instants, attr(lower, "instant") > attr(upper, "instant"), clock_later)
  later <- which(later)
  if (!length(later)) {
    swap <- which(instants & clock_later)
    turned <- lower[swap, , drop = FALSE]
    lower[swap, ] <- upper[swap, ]
    upper[swap, ] <- turned
    return(list(lower = lower, upper = upper))
  }
  stop(errorCondition(
    paste0(
      "`not_before` is later than `not_after` for ", length(later), " value",
      if (length(later) > 1L) "s", ", the first element ", later[[1L]], "."
    ),
    class = c("parttime_invalid_argument", "parttime_error")
  ))
}



# Whether each row of six clock fields `known` has a known year and no unknown
# field before a known one: the times it allows are then one interval, from
# fill_clock_low() to fill_clock_high() and the rest of its last second
is_interval <- function(known) {
  unknown <- is.na(known)
  gap <- unknown[, -ncol(unknown), drop = FALSE] & !unknown[, -1L, drop = FALSE]
  !unknown[, "year"] & rowSums(gap) == 0L
}

# The rows of `known` with their unknown fields at their least or greatest
fill_clock_low <- function(known) {
  least <- c(year = NA, month = 1, day = 1, hour = 0, min = 0, sec = 0)
  fill_clock_rows(known, least)
}

fill_clock_high <- function(known) {
  out <- fill_clock_rows(known, c(year = NA, month = 12, day = NA, hour = 23, min = 59, sec = 59))
  no_day <- is.na(out[, "day"])
  out[no_day, "day"] <- month_days(out[no_day, , drop = FALSE])
  out
}

fill_clock_rows <- function(known, with) {
  for (field in clock_fields) {
    unknown <- is.na(known[, field])
    known[unknown, field] <- with[[field]]
  }
  known
}

# Whether each row of `known` has every field `t` has, for complete rows `t`;
# FALSE where `t` is NA
consistent_rows <- function(known, t) {
  out <- rowSums(!is.na(known) & known != t) == 0L
  out & !is.na(t[, "year"])
}

# The earliest ("after") or latest ("before") time of each row of `known` not
# before (after) its row of `bound`, as a matrix with NA rows where the bound
# is not met or not given; the year of an unknown one comes from the bound
bound_one <- function(known, bound, direction) {
  n <- nrow(known)
  time <- matrix(NA_real_, n, length(clock_fields), dimnames = list(NULL, clock_fields))
  given <- !is.na(bound[, "year"])
  iv <- is_interval(known)

  # An interval meets a bound inside it at the bound itself; a bound at or
  # past its first (last) time changes nothing, and one beyond it is not met
  plain <- if (direction == "after") fill_clock_low(known) else fill_clock_high(known)
  inside <- given & iv & consistent_rows(known, bound)
  inside <- inside & if (direction == "after") {
    clock_seconds(bound) > clock_seconds(plain)
  } else {
    clock_seconds(bound) < clock_seconds(plain)
  }
  inside[is.na(inside)] <- FALSE
  time[inside, ] <- bound[inside, ]

  rest <- which(given & !iv)
  if (length(rest)) {
    time[rest, ] <- search_unique(known[rest, , drop = FALSE], bound[rest, , drop = FALSE], direction)
  }
  list(time = time, year_from_bound = is.na(known[, "year"]) & !is.na(time[, "year"]))
}

# nearest_consistent() for each row, once for each distinct row; NA where the
# bound is NA or not met
search_unique <- function(known, bound, direction) {
  key <- row_keys(cbind(known, bound))
  first <- which(!duplicated(key))
  found <- matrix(NA_real_, length(first), length(clock_fields), dimnames = list(NULL, clock_fields))
  for (j in seq_along(first)) {
    i <- first[[j]]
    if (is.na(bound[i, "year"])) next
    hit <- nearest_consistent(known[i, ], bound[i, ], direction)
    if (!is.null(hit)) found[j, ] <- hit
  }
  found[match(key, key[first]), , drop = FALSE]
}

# A text key for each row of a numeric matrix, exact for every double
row_keys <- function(m) {
  cols <- character(nrow(m))
  for (j in seq_len(ncol(m))) {
    cols <- paste(cols, sprintf("%a", m[, j]), sep = "|")
  }
  cols
}



# The middle imputation of each row of `known` within the bounds `lower` and
# `upper` (rows of NA for none): the time nearest the middle of its timespan
# that has every known field, ties to the earlier.  An unknown year takes the
# year of the earliest time not before `lower`, else the latest not after
# `upper`, and the middle is taken in that year.  A bound no time of the value
# meets is set aside, and both are where each is met alone but not together.
middle_within <- function(known, lower, upper) {
  has_lo <- !is.na(lower[, "year"])
  has_hi <- !is.na(upper[, "year"])

  # an unknown year from the bounds
  year_from_bound <- rep(FALSE, nrow(known))
  open_year <- which(is.na(known[, "year"]) & (has_lo | has_hi))
  if (length(open_year)) {
    year <- year_from_bounds(known[open_year, , drop = FALSE], lower[open_year, , drop = FALSE], upper[open_year, , drop = FALSE])
    known[open_year, "year"] <- year
    year_from_bound[open_year] <- !is.na(year)
    has_lo[open_year[is.na(year)]] <- FALSE
    has_hi[open_year[is.na(year)]] <- FALSE
  }

  iv <- is_interval(known)
  target <- matrix(NA_real_, nrow(known), length(clock_fields), dimnames = list(NULL, clock_fields))
  target[iv, ] <- interval_midpoint(known[iv, , drop = FALSE])
  # once for each distinct value
  gaps <- known[!iv, , drop = FALSE]
  key <- row_keys(gaps)
  first <- !duplicated(key)
  target[!iv, ] <- span_midpoint(gaps[first, , drop = FALSE])[match(key, key[first]), , drop = FALSE]

  time <- target
  # an interval: set aside a bound beyond it, then clamp into the rest, which
  # meet within the interval
  if (any(iv)) {
    low <- fill_clock_low(known[iv, , drop = FALSE])
    high <- fill_clock_high(known[iv, , drop = FALSE])
    lo <- lower[iv, , drop = FALSE]
    hi <- upper[iv, , drop = FALSE]
    t <- target[iv, , drop = FALSE]
    lo_met <- has_lo[iv] & (consistent_rows(known[iv, , drop = FALSE], lo) | clock_seconds(lo) <= clock_seconds(high))
    hi_met <- has_hi[iv] & (consistent_rows(known[iv, , drop = FALSE], hi) | clock_seconds(hi) >= clock_seconds(low))
    up <- lo_met & clock_seconds(t) < clock_seconds(lo)
    up[is.na(up)] <- FALSE
    t[up, ] <- lo[up, ]
    down <- hi_met & clock_seconds(hi) < clock_seconds(t)
    down[is.na(down)] <- FALSE
    t[down, ] <- hi[down, ]
    time[iv, ] <- t
  }

  rest <- which(!iv)
  if (length(rest)) {
    lo <- lower[rest, , drop = FALSE]
    hi <- upper[rest, , drop = FALSE]
    lo[!has_lo[rest], ] <- NA
    hi[!has_hi[rest], ] <- NA
    time[rest, ] <- nearest_unique(known[rest, , drop = FALSE], target[rest, , drop = FALSE], lo, hi)
  }
  list(time = time, year_from_bound = year_from_bound)
}

# The year each row of `known`, whose year is unknown, takes from its bounds:
# that of the earliest time not before `lower`, else of the latest not after
# `upper`; NA where neither is met, or where both are met alone but not
# together
year_from_bounds <- function(known, lower, upper) {
  after <- search_unique(known, lower, "after")
  before <- search_unique(known, upper, "before")
  year <- after[, "year"]
  year[is.na(year)] <- before[is.na(year), "year"]
  apart <- !is.na(after[, "year"]) & !is.na(upper[, "year"]) &
    clock_seconds(after) > clock_seconds(upper)
  year[apart] <- NA
  year
}

# The middle of each interval row of `known` (is_interval()): its first time
# and half the length of its last known field
interval_midpoint <- function(known) {
  low <- fill_clock_low(known)
  last <- rowSums(!is.na(known))
  half <- c(
    year = NA, month = NA, day = 43200, hour = 1800, min = 30, sec = 0
  )[last]
  year_days <- 365 + lubridate::leap_year(low[, "year"])
  half[last == 1L] <- year_days[last == 1L] * 43200
  half[last == 2L] <- month_days(low[last == 2L, , drop = FALSE]) * 43200
  seconds_to_clock(clock_seconds(low) + half)
}

# Clock times, as six fields, from seconds since 1970-01-01 00:00
seconds_to_clock <- function(seconds) {
  days <- floor(seconds / 86400)
  secs <- seconds - days * 86400
  out <- cbind(
    days_to_civil(days),
    hour = secs %/% 3600, min = (secs %% 3600) %/% 60, sec = secs %% 60
  )
  out[, clock_fields, drop = FALSE]
}

# nearest_to() for each row, setting aside a bound that is not met alone and
# both where each is met alone but not together; once for each distinct row
nearest_unique <- function(known, target, lower, upper) {
  key <- row_keys(cbind(known, target, lower, upper))
  first <- which(!duplicated(key))
  found <- matrix(NA_real_, length(first), length(clock_fields), dimnames = list(NULL, clock_fields))
  for (j in seq_along(first)) {
    i <- first[[j]]
    found[j, ] <- nearest_met(known[i, ], target[i, ], lower[i, ], upper[i, ])
  }
  found[match(key, key[first]), , drop = FALSE]
}

nearest_met <- function(known, target, lo, hi) {
  lo <- if (!is.na(lo[["year"]]) && !is.null(nearest_consistent(known, lo, "after"))) lo
  hi <- if (!is.na(hi[["year"]]) && !is.null(nearest_consistent(known, hi, "before"))) hi
  found <- nearest_to(known, target, lo, hi)
  if (is.null(found)) found <- nearest_to(known, target, NULL, NULL)
  found
}

# The time with every field of `known` nearest `target`, ties to the earlier,
# within `[lo, hi]` where they are given (six fields each, or NULL); NULL when
# no time of `known` is within them
nearest_to <- function(known, target, lo, hi) {
  if (!is.null(lo) && clock_before(target, lo)) target <- lo
  if (!is.null(hi) && clock_before(hi, target)) target <- hi
  down <- nearest_consistent(known, target, "before")
  up <- nearest_consistent(known, target, "after")
  if (!is.null(down) && !is.null(lo) && clock_before(down, lo)) down <- NULL
  if (!is.null(up) && !is.null(hi) && clock_before(hi, up)) up <- NULL
  if (is.null(down)) return(up)
  if (is.null(up)) return(down)
  if (clock_seconds(up) - clock_seconds(target) < clock_seconds(target) - clock_seconds(down)) up else down
}

# whether clock time `a` is before `b`, six fields each
clock_before <- function(a, b) {
  clock_seconds(a) < clock_seconds(b)
}

# seconds from 1970-01-01 00:00 of clock times, six fields each (a vector or
# the rows of a matrix)
clock_seconds <- function(x) {
  if (is.null(dim(x))) x <- matrix(x, nrow = 1L, dimnames = list(NULL, names(x)))
  (civil_to_days(x[, "year"], x[, "month"]) + x[, "day"] - 1) * 86400 +
    x[, "hour"] * 3600 + x[, "min"] * 60 + x[, "sec"]
}

# The clock time, as six fields, in the middle of the timespan each row of six
# clock fields `known` denotes; an unknown year is the year of time_mid()
span_midpoint <- function(known) {
  if (!nrow(known)) return(known)
  m <- cbind(known, tzhour = 0)
  m[is.na(m[, "year"]), "year"] <- vctrs::field(time_mid(), "pttm_mat")[1, "year"]
  span <- complete_timespan(as.timespan(new_partial_time(m)))
  arr <- vctrs::field(span, "tmspn_arr")
  middle <- (clock_seconds(extract(arr, , clock_fields, "lb", drop = 3)) +
    clock_seconds(extract(arr, , clock_fields, "ub", drop = 3))) / 2
  seconds_to_clock(middle)
}
