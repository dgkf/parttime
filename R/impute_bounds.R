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

    if (k == 7L) {
      if (valid_clock(candidate)) return(candidate)
      next
    }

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
# A second is continuous, so an unknown one past the bound's is found by the
# bound itself, not here.
field_steps <- function(known, from, field, after) {
  if (!is.na(known)) {
    past <- if (after) known > from else known < from
    return(if (past) known else numeric(0))
  }
  if (field == "sec") return(numeric(0))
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



#' Apply a bound to imputed values
#'
#' @param result the imputed `partial_time`
#' @param recorded the field matrix of the values before imputation
#' @param bound the bound from read_bound()
#' @param direction `"after"` for `not_before`, `"before"` for `not_after`
#' @param tz the offset imputed where a value has none, in minutes
#' @param res as for impute_time(): fields after it that were unknown stay so
#' @return `result` with the bounded values replaced, and the attribute
#'   `bounded`, whether each value took its time from the bound
#' @noRd
apply_bound <- function(result, recorded, bound, direction, tz, res = NULL) {
  bounded <- rep(FALSE, length(result))
  if (is.null(bound)) return(structure(result, bounded = bounded))

  rows <- which(!is.na(result) & !is.na(bound[, "year"]))
  if (!length(rows)) return(structure(result, bounded = bounded))

  offset <- recorded[rows, "tzhour"]
  offset[is.na(offset)] <- tz / 60
  local <- bound_at_offset(bound[rows, , drop = FALSE], offset)

  out <- vctrs::field(result, "pttm_mat")
  last <- if (is.null(res)) length(clock_fields) else min(resolution_field(res), length(clock_fields))
  for (j in seq_along(rows)) {
    i <- rows[[j]]
    found <- nearest_consistent(
      recorded[i, clock_fields], local[j, clock_fields], direction
    )
    if (is.null(found)) next
    beyond <- seq_along(clock_fields) > last & is.na(recorded[i, clock_fields])
    found[beyond] <- NA
    out[i, clock_fields] <- found
    bounded[[i]] <- TRUE
  }
  vctrs::field(result, "pttm_mat") <- out
  structure(result, bounded = bounded)
}



#' The middle imputation of each value
#'
#' The time nearest the midpoint of the timespan a value denotes that has every
#' field the value knows, with ties to the earlier.  An unknown year is the
#' year of time_mid() for the midpoint.  Bounds move the midpoint into
#' `[not_before, not_after]` and keep the result there where the value allows;
#' bounds that no time of the value meets are set aside.
#'
#' @inheritParams apply_bound
#' @param not_before,not_after bounds from read_bound(), or `NULL`
#' @return `result` with the middle time written into each value that is not
#'   missing, and the attribute `bounded`, whether a bound gave the time
#' @noRd
apply_mid <- function(result, recorded, not_before, not_after, tz, res = NULL) {
  n <- length(result)
  bounded <- rep(FALSE, n)
  rows <- which(!is.na(result))
  if (!length(rows)) return(structure(result, bounded = bounded))

  offset <- recorded[rows, "tzhour"]
  offset[is.na(offset)] <- tz / 60
  target <- span_midpoint(recorded[rows, , drop = FALSE])
  lower <- if (!is.null(not_before)) bound_at_offset(not_before[rows, , drop = FALSE], offset)
  upper <- if (!is.null(not_after)) bound_at_offset(not_after[rows, , drop = FALSE], offset)

  # A middle that has every known field is the result, which is most values:
  # a value knows no field after one it does not know
  clamped <- target
  if (!is.null(lower)) {
    move <- !is.na(lower[, "year"]) & clock_seconds(clamped) < clock_seconds(lower[, clock_fields, drop = FALSE])
    clamped[move & !is.na(move), ] <- lower[move & !is.na(move), clock_fields]
  }
  if (!is.null(upper)) {
    move <- !is.na(upper[, "year"]) & clock_seconds(upper[, clock_fields, drop = FALSE]) < clock_seconds(clamped)
    clamped[move & !is.na(move), ] <- upper[move & !is.na(move), clock_fields]
  }
  known_all <- recorded[rows, clock_fields, drop = FALSE]
  direct <- rowSums(!is.na(known_all) & known_all != clamped) == 0L

  out <- vctrs::field(result, "pttm_mat")
  last <- if (is.null(res)) length(clock_fields) else min(resolution_field(res), length(clock_fields))
  found_all <- clamped
  bounded[rows[direct]] <- rowSums(clamped[direct, , drop = FALSE] != target[direct, , drop = FALSE]) > 0L
  for (j in which(!direct)) {
    i <- rows[[j]]
    known <- known_all[j, ]
    lo <- if (!is.null(lower) && !is.na(lower[j, "year"])) lower[j, clock_fields]
    hi <- if (!is.null(upper) && !is.na(upper[j, "year"])) upper[j, clock_fields]
    found <- nearest_to(known, target[j, ], lo, hi)
    if (!is.null(lo) || !is.null(hi)) {
      if (is.null(found)) {
        found <- nearest_to(known, target[j, ], NULL, NULL)
      } else {
        bounded[[i]] <- !identical(found, nearest_to(known, target[j, ], NULL, NULL))
      }
    }
    found_all[j, ] <- found
  }
  beyond <- col(known_all) > last & is.na(known_all)
  found_all[beyond] <- NA
  out[rows, clock_fields] <- found_all
  vctrs::field(result, "pttm_mat") <- out
  structure(result, bounded = bounded)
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
  if (is.null(dim(x))) x <- matrix(x, nrow = 1L, dimnames = list(NULL, clock_fields))
  (civil_to_days(x[, "year"], x[, "month"]) + x[, "day"] - 1) * 86400 +
    x[, "hour"] * 3600 + x[, "min"] * 60 + x[, "sec"]
}

# The clock time, as six fields, in the middle of the timespan each row of the
# field matrix `m` denotes, read at its own clock; an unknown year is the year
# of time_mid()
span_midpoint <- function(m) {
  m[is.na(m[, "year"]), "year"] <- vctrs::field(time_mid(), "pttm_mat")[1, "year"]
  m[, "tzhour"] <- 0
  span <- complete_timespan(as.timespan(new_partial_time(m)))
  arr <- vctrs::field(span, "tmspn_arr")
  middle <- (clock_seconds(extract(arr, , clock_fields, "lb", drop = 3)) +
    clock_seconds(extract(arr, , clock_fields, "ub", drop = 3))) / 2
  days <- floor(middle / 86400)
  secs <- middle - days * 86400
  cbind(
    days_to_civil(days),
    hour = secs %/% 3600, min = (secs %% 3600) %/% 60, sec = secs %% 60
  )[, clock_fields, drop = FALSE]
}
