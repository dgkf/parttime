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
#' * A value recorded with a UTC offset is converted with [to_gmt()], so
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
#' * A value with no time of day is placed by its date as written, whatever
#'   its offset, because an offset has no hour to move.
#'
#' Values with the same key share a rank, so `order(x, y)` goes on to `y` for
#' them.  A wholly missing value ranks `NA`, so `sort()` drops it as it does
#' for any other vector, and `order()` puts it last.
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
#' y[1] < y[2]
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
# offset.  A row whose offset is unknown or zero is returned as written:
# `to_gmt()` has nothing to subtract for it.
utc_fields <- function(x) {
  fields <- vctrs::field(x, "pttm_mat")
  offset <- fields[, "tzhour"]
  shift <- which(!is.na(offset) & offset != 0)
  if (length(shift)) {
    fields[shift, ] <- to_gmt(fields[shift, , drop = FALSE])
  }
  fields[, colnames(fields) != "tzhour", drop = FALSE]
}
