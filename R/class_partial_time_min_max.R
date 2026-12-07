# The least or the greatest of the values in `...`, by `f`, which is `min` or
# `max` and is named by `fname` in the warning for no values.
min_max_handler <- function(f, fname, ..., na.rm = FALSE, na.warn = TRUE) {
  x <- do.call(vctrs::vec_c, lapply(list(...), as.parttime))
  if (na.rm) x <- x[!is.na(x)]

  if (!length(x)) {
    warning("no non-missing arguments to ", fname, "; returning NA")
    return(vctrs::vec_init(x, 1L))
  }

  fields <- vctrs::field(x, "pttm_mat")
  all_na <- colSums(!is.na(fields)) == 0
  if (na.rm && na.warn && any(all_na)) {
    warning("no non-missing arguments for parttime fields ",
      spoken_list(colnames(fields)[all_na], quote = TRUE),
      "; leaving as NA.")
  }

  x[min_max_row(f, utc_fields(x), na.rm = na.rm)]
}



# The row of `fields` holding the least or the greatest value, by `f`.  The
# fields are compared from the first column on, among the rows still level
# after the columns before.  An unknown field is a missing value: with `na.rm`
# the rows where it is known are compared and the others set aside; without,
# the rows where it is unknown stay level and the others are set aside, as an
# `NA` wins in `max(c(1, NA))`.  A column unknown in every row settles nothing.
min_max_row <- function(f, fields, na.rm = FALSE) {
  rows <- seq_len(nrow(fields))
  for (j in seq_len(ncol(fields))) {
    if (length(rows) == 1) break
    values <- fields[rows, j]
    known <- !is.na(values)
    if (!any(known)) next
    if (na.rm || all(known)) {
      rows <- rows[known][values[known] == f(values[known])]
    } else {
      rows <- rows[!known]
    }
  }
  rows[1]
}



#' Get the maximum of a parttime vector
#'
#' @details
#' Values are compared as they read in UTC, so a value recorded with a UTC
#' offset is placed by the time it denotes and not by the time as written:
#' `23:00-05:00` is later than `03:00Z` on the next day.  The value returned
#' keeps the offset it was written with.  A value whose offset is unknown is
#' compared as written.  [xtfrm.partial_time()] describes the key, which
#' `sort()` and `order()` use too, and the two cases in which a partial value
#' with an offset is placed otherwise than `<` finds.
#'
#' The result is always one of the values given, never a mixture of fields
#' from several.  Of no values, or of only missing values with `na.rm = TRUE`,
#' it is a missing value, with a warning.
#'
#' @section Partial values:
#' An unknown field is treated as `NA` is in `max(c(1, NA))`.  The fields are
#' compared in turn from the year down, each among the values that are still
#' level on the fields before it.
#'
#' * With `na.rm = FALSE`, when any of the values still level has the field
#'   unknown, those values stay and the others are set aside: what is unknown
#'   could be anything, so a value that says more cannot be preferred to it.
#'   Both `max()` and `min()` of `"2019"` and `"2019-02"` are therefore
#'   `"2019"`.  The result is the value that says least among those that share
#'   the greatest (for `min()`, the least) leading fields.  A wholly missing
#'   value has every field unknown, so the result is missing when there is one.
#' * With `na.rm = TRUE`, an unknown field is set aside instead: the values
#'   that have the field are compared and the others are dropped, so `max()`
#'   of `"2019"` and `"2019-02"` is `"2019-02"`.  Wholly missing values are
#'   dropped first.  Unless `na.warn = FALSE`, a warning names the fields that
#'   are unknown in every value, which stay unknown in the result.
#'
#' A field unknown in every value still level decides nothing, and the next
#' field is compared.
#'
#' @section Elementwise extremes:
#' parttime has no `pmax()` or `pmin()` of its own.  [base::pmax()] and
#' [base::pmin()] work on a `partial_time` through `<`, [is.na()] and
#' assignment: they recycle and treat a missing value as they do for any
#' vector, and they follow the UTC offset as `<` does.
#'
#' Give them `partial_time` arguments: convert anything else with
#' [as.parttime()] first.
#'
#' * The first argument must be a `partial_time`.  With text first, as in
#'   `pmax("2020", x)`, base R returns a list and gives no warning.
#' * A `Date` or a `POSIXct` among the arguments stops with the error
#'   "'list' object cannot be coerced to type 'double'", because `<` is not
#'   defined between one of those and a `partial_time`.
#'   `pmax(x, as.parttime(d))` works.
#'
#' Where `<` cannot say which of two values is the earlier, the value of the
#' argument that comes first is kept, so the result can depend on the order of
#' the arguments.  That is so for `"2017"` and `"2017-01"`, and for two values
#' with unknown offsets that are about a day apart or less.  Their `na.rm`
#' concerns wholly missing values only, not unknown fields.
#'
#' @param ... `partial_time` vectors, or values [as.parttime()] converts.  They
#'   are combined into one vector.
#' @param na.rm whether missing values and unknown fields are set aside.  See
#'   "Partial values".
#' @param na.warn whether to warn, when `na.rm` is `TRUE`, of the fields that
#'   are unknown in every value.
#'
#' @return For `max()`, a `partial_time` of length one.  For `range()`, a
#'   `partial_time` of length two: the minimum, then the maximum.
#'
#' @examples
#' x <- as.parttime(c("2019", "2018", "2019-02", "2018-03"))
#'
#' # the month of "2019" is unknown, so it may be later than February 2019
#' max(x)
#' # and that of "2018" may be earlier than March 2018
#' min(x)
#' range(x)
#'
#' # setting unknown fields aside
#' max(x, na.rm = TRUE, na.warn = FALSE)
#' min(x, na.rm = TRUE, na.warn = FALSE)
#'
#' # 23:00-05:00 is 04:00 in UTC on the next day
#' max(as.parttime(c("2020-01-01T03:00Z", "2019-12-31T23:00-05:00")))
#'
#' @export
max.partial_time <- function(..., na.rm = FALSE, na.warn = TRUE) {
  min_max_handler(max, "max", ..., na.rm = na.rm, na.warn = na.warn)
}



#' Get the minimum of a parttime vector
#'
#' @inherit max.partial_time details
#' @inheritSection max.partial_time Partial values
#' @inheritSection max.partial_time Elementwise extremes
#' @inheritParams max.partial_time
#'
#' @return A `partial_time` of length one.
#'
#' @examples
#' x <- as.parttime(c("2019", "2018", "2019-02", "2018-03"))
#' min(x)
#' min(x, na.rm = TRUE, na.warn = FALSE)
#'
#' @export
min.partial_time <- function(..., na.rm = FALSE, na.warn = TRUE) {
  min_max_handler(min, "min", ..., na.rm = na.rm, na.warn = na.warn)
}



#' @rdname max.partial_time
#' @export
range.partial_time <- function(..., na.rm = FALSE, na.warn = TRUE) {
  # min() gives the warning that names fields unknown in every value, so that
  # it is given once
  c(
    min(..., na.rm = na.rm, na.warn = na.warn),
    max(..., na.rm = na.rm, na.warn = FALSE)
  )
}
