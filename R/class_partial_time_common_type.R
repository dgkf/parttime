#' Common type of a partial_time and a date or date-time
#'
#' Combining a `partial_time` with a `Date`, a `POSIXct` or a `POSIXlt` gives a
#' `partial_time`, whichever comes first.  That is what [vctrs::vec_c()],
#' `dplyr::bind_rows()`, `dplyr::if_else()`, `dplyr::coalesce()` and joins use,
#' and `c()` when its first argument is a `partial_time`.
#'
#' The other values are converted as [as.parttime()] converts them: a `Date`
#' has no time of day, and a `POSIXct` or `POSIXlt` keeps the offset it has at
#' that instant.
#'
#' Text has no common type with a `partial_time`, so those functions refuse
#' the combination, as they refuse a `Date` with text.  Text that does not
#' parse would otherwise become a missing value, and a join would match it to
#' a missing key.  Convert text with [as.parttime()] first.  `c()` with a
#' `partial_time` first does that itself; see [c.partial_time()].
#'
#' @param x,y vectors, one of them a `partial_time`
#' @param ... unused
#'
#' @return An empty `partial_time`, the type of the combination.
#'
#' @examples
#' x <- as.parttime(c("2019", "2020-02"))
#' vctrs::vec_c(x, as.Date("2022-05-06"))
#' vctrs::vec_c(as.Date("2022-05-06"), x)
#'
#' # text is converted first
#' vctrs::vec_c(x, as.parttime("2021-03-04"))
#'
#' @name vec_ptype2.partial_time
#' @method vec_ptype2 partial_time.Date
#' @exportS3Method vctrs::vec_ptype2 partial_time.Date
vec_ptype2.partial_time.Date <- function(x, y, ...) {
  vctrs::vec_ptype(x)
}



#' @rdname vec_ptype2.partial_time
#' @method vec_ptype2 Date.partial_time
#' @exportS3Method vctrs::vec_ptype2 Date.partial_time
vec_ptype2.Date.partial_time <- function(x, y, ...) {
  vctrs::vec_ptype(y)
}



#' @rdname vec_ptype2.partial_time
#' @method vec_ptype2 partial_time.POSIXct
#' @exportS3Method vctrs::vec_ptype2 partial_time.POSIXct
vec_ptype2.partial_time.POSIXct <- function(x, y, ...) {
  vctrs::vec_ptype(x)
}



#' @rdname vec_ptype2.partial_time
#' @method vec_ptype2 POSIXct.partial_time
#' @exportS3Method vctrs::vec_ptype2 POSIXct.partial_time
vec_ptype2.POSIXct.partial_time <- function(x, y, ...) {
  vctrs::vec_ptype(y)
}



#' @rdname vec_ptype2.partial_time
#' @method vec_ptype2 partial_time.POSIXlt
#' @exportS3Method vctrs::vec_ptype2 partial_time.POSIXlt
vec_ptype2.partial_time.POSIXlt <- function(x, y, ...) {
  vctrs::vec_ptype(x)
}



#' @rdname vec_ptype2.partial_time
#' @method vec_ptype2 POSIXlt.partial_time
#' @exportS3Method vctrs::vec_ptype2 POSIXlt.partial_time
vec_ptype2.POSIXlt.partial_time <- function(x, y, ...) {
  vctrs::vec_ptype(y)
}



# vctrs looks a cast up by the first class of the value alone, which for a
# date-time is "POSIXct" or "POSIXlt", so the "POSIXt" method is not found
# from there.
#' @exportS3Method vec_cast.partial_time POSIXct
vec_cast.partial_time.POSIXct <- function(x, to, ...) {
  vec_cast.partial_time.POSIXt(x, to, ...)
}



#' @exportS3Method vec_cast.partial_time POSIXlt
vec_cast.partial_time.POSIXlt <- function(x, to, ...) {
  vec_cast.partial_time.POSIXt(x, to, ...)
}
