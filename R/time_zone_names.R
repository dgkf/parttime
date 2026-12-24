# Time zone names in the `tz` of the imputation functions.  A value given a
# zone takes the offset the zone has at the value's imputed local date-time,
# so that daylight saving time and historical changes of a zone come out as
# they were.



#' Read the `tz` of an imputation
#'
#' @param tz numbers of minutes, text among "UTC", "GMT", "Z", "+HHMM",
#'   "+HH:MM" and "+HH", time zone names (`OlsonNames()`), or `NA`: one value,
#'   or one for each value imputed
#' @param n the number of values imputed
#' @return A list of `minutes`, the offset of each value in minutes (`NA` for a
#'   zone or `NA`), and `zone`, the zone name of each value (`NA` where it has
#'   none)
#' @noRd
impute_zones <- function(tz, n) {
  # text or numbers of another class, such as I("+0530") or a glue string,
  # are read as their values; a factor, and a date-time or a duration, whose
  # numbers are not minutes, are refused
  time_class <- inherits(tz, c("factor", "Date", "POSIXt", "difftime"))
  if (is.atomic(tz) && !time_class) tz <- unclass(tz)
  ok_type <- is.atomic(tz) && !time_class &&
    (is.numeric(tz) || is.character(tz) || (is.logical(tz) && all(is.na(tz))))
  if (!ok_type || !length(tz) || !(length(tz) %in% c(1L, n))) {
    stop_bad_tz(paste0(
      "`tz` must be one offset or time zone name, or one for each of the ", n,
      " values, as numbers of minutes, text such as \"+0530\" or ",
      "\"America/New_York\", or NA"
    ))
  }
  # read before recycling, so that a name is checked where there is no value
  minutes <- rep(NA_real_, length(tz))
  zone <- rep(NA_character_, length(tz))

  if (is.numeric(tz)) {
    if (any(is.infinite(tz))) {
      stop_bad_tz("`tz` must be a finite number of minutes")
    }
    # NaN, as NA, is no offset
    minutes <- as.numeric(tz)
    minutes[is.na(minutes)] <- NA_real_
  } else if (is.character(tz)) {
    read <- read_offset_text(tz)
    minutes <- read$minutes
    named <- read$not_offset
    unknown <- named & !tz %in% OlsonNames()
    if (any(unknown)) {
      stop_bad_tz(paste0(
        "`tz` is \"", tz[unknown][[1L]], "\", which is neither an offset ",
        "(\"UTC\", \"GMT\", \"Z\", \"+HHMM\", \"+HH:MM\" or \"+HH\") nor a ",
        "time zone name in `OlsonNames()`"
      ))
    }
    zone[named] <- tz[named]
  }
  list(minutes = rep_len(minutes, n), zone = rep_len(zone, n))
}

stop_bad_tz <- function(why) {
  stop(errorCondition(
    paste0(why, ". See `?impute_time`."),
    class = c("parttime_invalid_argument", "parttime_error"),
    call = NULL
  ))
}



#' The offset of a time zone at local date-times
#'
#' The offset that `zone` has at each local date-time, where the clocks of the
#' zone show it.  A local time that the zone skips, in a change that puts its
#' clocks forward, takes the offset after the change.  A local time that the
#' zone shows twice, in a change that puts them back, takes `NA`, since either
#' offset is possible.  The zone is read to the second and the offset returned
#' to the minute, truncated as "%z" writes it, so that a local time shown twice
#' by offsets a few seconds apart, as in a change of local mean time, is `NA`
#' though both write as the same minute.
#'
#' @param local six clock fields, complete, for each date-time
#' @param zone one time zone name
#' @return The offset in hours of each date-time, to the minute
#' @noRd
zone_offset_at_local <- function(local, zone) {
  as_utc <- clock_seconds(local)
  # the offsets in effect within a day of the local time; a local time is
  # shown with offset `o` where the zone has `o` at the instant it names with it
  before <- zone_seconds_at_instant(as_utc - 86400, zone)
  after <- zone_seconds_at_instant(as_utc + 86400, zone)
  shows <- zone_shows(as_utc, before, zone)
  shows_after <- zone_shows(as_utc, after, zone)

  # shown with one offset, or with both where they differ: a local time shown
  # twice has no one offset
  out <- rep(NA_real_, length(as_utc))
  once_before <- shows & (!shows_after | before == after)
  out[once_before] <- before[once_before]
  out[!shows & shows_after] <- after[!shows & shows_after]
  # skipped: the clocks went from before the change straight past it
  skipped <- !shows & !shows_after
  out[skipped] <- zone_seconds_at_instant(as_utc[skipped] - before[skipped], zone)
  trunc(out / 60) / 60
}

# Whether the local times `as_utc` (seconds, as if at UTC) are shown by `zone`
# with the offsets `offset` (seconds)
zone_shows <- function(as_utc, offset, zone) {
  zone_seconds_at_instant(as_utc - offset, zone) == offset
}

# The offset in whole seconds of `zone` at instants given as seconds since
# 1970-01-01 00:00 UTC: the zone's clock at the instant, less the instant
zone_seconds_at_instant <- function(seconds, zone) {
  if (!length(seconds)) return(numeric(0))
  lt <- as.POSIXlt(.POSIXct(seconds, "UTC"), tz = zone)
  clock <- cbind(
    year = lt$year + 1900, month = lt$mon + 1, day = lt$mday,
    hour = lt$hour, min = lt$min, sec = lt$sec
  )
  round(clock_seconds(clock) - seconds)
}

# The clock of `zone` at the instants of complete field matrix rows `fields`
# (with their offsets), as six clock fields
zone_clock <- function(fields, zone) {
  instant <- clock_seconds(fields[, clock_fields, drop = FALSE]) - fields[, "tzhour"] * 3600
  seconds_to_clock(instant + zone_seconds_at_instant(instant, zone))
}



# `mat`, the field matrix of imputed values, with the offset of each value
# that `zone` names filled in where `recorded`, the fields before imputation,
# had none and the value is complete to the second; other values given a zone
# are left with no offset.  Each zone is resolved for all its values at once.
resolve_zone_offsets <- function(mat, recorded, zone) {
  given <- !is.na(zone) & is.na(recorded[, "tzhour"])
  if (!any(given)) return(mat)
  complete <- rowSums(is.na(mat[, clock_fields, drop = FALSE])) == 0L
  mat[given & !complete, "tzhour"] <- NA_real_
  rows <- given & complete
  for (z in unique(zone[rows])) {
    i <- which(rows & zone == z)
    mat[i, "tzhour"] <- zone_offset_at_local(mat[i, clock_fields, drop = FALSE], z)
  }
  mat
}
