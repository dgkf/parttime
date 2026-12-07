#' Common type of a partial_time and a date, date-time or text
#'
#' Combining a `partial_time` with a `Date`, a `POSIXct` or a character vector
#' gives a `partial_time`, whichever comes first.  That is what
#' [vctrs::vec_c()], `dplyr::bind_rows()`, `dplyr::if_else()` and the like use,
#' and `c()` when its first argument is a `partial_time`.
#'
#' The other values are converted as [as.parttime()] converts them: a `Date`
#' has no time of day, a `POSIXct` keeps the offset it has at that instant, and
#' text is parsed as ISO 8601, with a warning and a missing value for text
#' that does not parse.
#'
#' @param x,y vectors, one of them a `partial_time`
#' @param ... unused
#'
#' @return An empty `partial_time`, the type of the combination.
#'
#' @examples
#' x <- as.parttime(c("2019", "2020-02"))
#' vctrs::vec_c(x, "2021-03-04", as.Date("2022-05-06"))
#' vctrs::vec_c(as.Date("2022-05-06"), x)
#'
#' @name vec_ptype2.partial_time
#' @method vec_ptype2 partial_time.character
#' @exportS3Method vctrs::vec_ptype2 partial_time.character
vec_ptype2.partial_time.character <- function(x, y, ...) {
  vctrs::vec_ptype(x)
}



#' @rdname vec_ptype2.partial_time
#' @method vec_ptype2 character.partial_time
#' @exportS3Method vctrs::vec_ptype2 character.partial_time
vec_ptype2.character.partial_time <- function(x, y, ...) {
  vctrs::vec_ptype(y)
}



#' @rdname vec_ptype2.partial_time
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



# vctrs looks a cast up by the first class of the value alone, which for a
# date-time is "POSIXct", so the "POSIXt" method is not found from there.
#' @exportS3Method vec_cast.partial_time POSIXct
vec_cast.partial_time.POSIXct <- function(x, to, ...) {
  vec_cast.partial_time.POSIXt(x, to, ...)
}
