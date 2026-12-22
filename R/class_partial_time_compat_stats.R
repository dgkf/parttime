#' Put partial_times in order
#'
#' `base::sort()` and `base::order()` reach a classed vector through
#' [base::xtfrm()]; [vctrs::vec_order()], [vctrs::vec_sort()] and
#' `dplyr::arrange()` reach it through [vctrs::vec_proxy_compare()].  The two
#' methods here use one key, so base R and vctrs put a `partial_time` in the
#' same order.  [min()], [max()] and [range()] use the same key.
#'
#' @details
#' The key is the date and time of each value as it reads in UTC, compared
#' field by field from the year down.
#'
#' * A value recorded with a UTC offset is converted to UTC, so
#'   `10:00+05:00`, which is 05:00 in UTC, comes before `08:00Z`.  `<` makes the
#'   same conversion, so for values with every field known the order agrees
#'   with `<`.  Only the key is converted: the values keep the offset they were
#'   written with.
#' * A value whose offset is unknown cannot be converted.  That arises when the
#'   option `parttime.assume_tz_offset` was `NA` as the value was made; see
#'   [parttime_options].  Such a value is placed by its date and time as
#'   written, which is where it would be if it were in UTC.
#' * An unknown field comes after every known value of that field, so of
#'   values that agree as far as they go, the one that says more comes first:
#'   `"2015-04-13"`, then `"2015-04"`, then `"2015"`.
#'
#' Values with the same key share a rank, so `order(x, y)` goes on to `y` for
#' them.  A wholly missing value ranks `NA`, so `sort()` drops it as it does
#' for any other vector, and `order()` puts it last.
#'
#' @section Partial values with an offset:
#' The order agrees with `<` for values with every field known.  For a partial
#' value with an offset other than zero it need not: only the fields that are
#' known are converted, so the key can place such a value on the other side of
#' a value that `<` finds it definitely before or after.  There are two cases.
#'
#' * A value with no time of day is placed by its date as written, because an
#'   offset has no hour to move.  The first of January 2020 at `+05:00` ends at
#'   19:00 in UTC on that day, so `<` finds it before `2020-01-01T20:00Z`.  Its
#'   key has the same date and an unknown hour, which comes last, so it is
#'   sorted after.
#' * A value with its hour known and its minute unknown, at an offset that has
#'   minutes, has the hours of the offset subtracted and not the minutes.  Ten
#'   o'clock at `+05:30` lies between 04:30 and 05:30 in UTC, so `<` finds it
#'   before `05:45Z` on that day.  Its key has hour 5 and an unknown minute, so
#'   it is sorted after.
#'
#' Neither arises for a value at offset zero, which needs no conversion.
#'
#' @param x a partial_time object
#' @param ... unused
#'
#' @return For `xtfrm()`, an integer vector of ranks.  For
#'   `vec_proxy_compare()`, a data frame of the year, month, day, hour, minute
#'   and second in UTC, one row per element.
#'
#' @examples
#' x <- as.parttime(c("2015-04-13", "2015", "2015-04", "2014-12-31"))
#' order(x)
#' format(sort(x))
#'
#' # 10:00+05:00 is 05:00 in UTC, so it is the earlier of the two
#' y <- as.parttime(c("2020-01-01T08:00Z", "2020-01-01T10:00+05:00"))
#' order(y)
#' y[2] < y[1]
#'
#' @export
xtfrm.partial_time <- function(x) {
  key <- vctrs::vec_proxy_compare(x)
  # the place of each key among the distinct keys in order
  ranks <- vctrs::vec_match(key, vctrs::vec_sort(vctrs::vec_unique(key)))
  ranks[is.na(x)] <- NA_integer_
  ranks
}



#' @rdname xtfrm.partial_time
#' @exportS3Method vctrs::vec_proxy_compare
vec_proxy_compare.partial_time <- function(x, ...) {
  key <- utc_fields(x)
  rownames(key) <- NULL
  as.data.frame(key)
}



# The date and time fields of each element as they read in UTC, without the
# offset.  A row whose offset is unknown or zero is returned as written.  A
# row that lacks a field its offset moves is shifted as far as its known
# fields go, which `to_gmt()` does not do: the key must place every value,
# and this places it nearer its instant than its fields as written would.
utc_fields <- function(x) {
  fields <- vctrs::field(x, "pttm_mat")
  offset <- fields[, "tzhour"]
  shift <- which(!is.na(offset) & offset != 0)
  if (length(shift)) {
    fields[shift, ] <- shift_to_utc(fields[shift, , drop = FALSE])
  }
  fields[, colnames(fields) != "tzhour", drop = FALSE]
}
