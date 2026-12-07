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
#' `sort()` and `order()` use too.
#'
#' @section Elementwise extremes:
#' parttime has no `pmax()` or `pmin()` of its own.  [base::pmax()] and
#' [base::pmin()] work on a `partial_time` through `<`, [is.na()] and
#' assignment: they recycle and treat a missing value as they do for any
#' vector, and they follow the UTC offset as `<` does.  The first argument must
#' be a `partial_time`.
#'
#' Where `<` cannot say which of two values is the earlier, the value of the
#' argument that comes first is kept, so the result can depend on the order of
#' the arguments.  That is so for `"2017"` and `"2017-01"`, and for two values
#' with unknown offsets that are about a day apart or less.  Their `na.rm`
#' concerns wholly missing values only, not unknown fields.
#'
#' @param ... partial_time objects
#' @param na.rm whether \code{NA} should be removed when calculating max
#' @param na.warn whether to raise a warning for \code{NA}
#'
#' @return For `max()`, a `partial_time` scalar.  For `range()`, a
#'   `partial_time` of length two: the minimum, then the maximum.
#'
#' @examples
#' max(parttime(c("2019", "2018", "2019-02", "2018-03")))
#'
#' @export
max.partial_time <- function(..., na.rm = FALSE, na.warn = TRUE) {
  min_max_handler(max, "max", ..., na.rm = na.rm, na.warn = na.warn)
}



#' Get the minimum of aparttime vector
#'
#' @inherit max.partial_time details
#' @inheritSection max.partial_time Elementwise extremes
#'
#' @param ... partial_time objects
#' @param na.rm whether \code{NA} should be removed when calculating min
#' @param na.warn whether to raise a warning for \code{NA}
#'
#' @return A `partial_time` scalar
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
