minimally_increment <- function(x) {
  UseMethod("minimally_increment")
}


#' @export
minimally_increment.partial_time <- function(x) {
  vctrs::field(x, "pttm_mat") <- minimally_increment(vctrs::field(x, "pttm_mat"))
  x
}


# The end of the times a row can denote.  The last known field is the one that
# steps on, and an unknown field to its left is at its latest when it does: the
# 13th of an unknown month of 2015 ends as 14 December begins.  A row known to
# the second is not stepped; once the unknown fields to its left are filled it
# names its own latest time.  A row with no known field is left as it is.
#' @export
minimally_increment.matrix <- function(x) {
  col_inc <- colnames(x) %in% "inclusive"
  col_tz <- colnames(x) == "tzhour"
  dt <- x[, !col_tz & !col_inc, drop = FALSE]

  # fill unknown fields to the left of the last known field with their latest
  last <- apply(dt, 1, Position, f = Negate(is.na), right = TRUE)
  gap <- which(is.na(dt) & col(dt) < last)
  if (length(gap)) {
    latest <- vctrs::field(time_max(), "pttm_mat")[1, colnames(dt)]
    day_gap <- which(is.na(dt[, "day"]) & .i(dt, 2, "day") < last)
    recorded <- dt
    dt[gap] <- latest[col(dt)[gap]]
    # 29 February of an unknown year is at its latest in 9996, not 9999
    dt <- fit_recorded_day(dt, recorded, "earlier")
    dt[day_gap, "day"] <- month_days(dt)[day_gap]
  }

  # increment last available time field
  step <- which(last < ncol(dt))
  last_indx <- cbind(step, last[step])
  dt[last_indx] <- dt[last_indx] + 1

  x[, !col_tz & !col_inc] <- dt
  x[, !col_inc] <- reflow_fields(x[, !col_inc, drop = FALSE])
  x
}


# The times that imputation fills from.  None has an offset: the offset a value
# is imputed with is the `tz` of the imputation, whatever offset is assumed for
# a value that is read without one.
time_min <- function() {
  parttime(0, 1, 1, 0, 0, 0, tzhour = NA)
}

time_mid <- function() {
  parttime(0, 6, 15, 12, 30, 30, tzhour = NA)
}

# The last whole second.  A fraction here would be written into every value
# imputed to its maximum, as precision that nothing recorded.
time_max <- function() {
  parttime(9999, 12, 31, 23, 59, 59, tzhour = NA)
}
