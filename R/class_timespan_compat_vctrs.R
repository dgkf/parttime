#' @importFrom vctrs vec_ptype_full
#' @export
vec_ptype_full.timespan <- function(x, ...) {
  "timespan"
}



#' @importFrom vctrs vec_ptype_abbr
#' @export
vec_ptype_abbr.timespan <- function(x, ..., prefix_named, suffix_shape) {
  "tmspn"
}



#' @importFrom vctrs obj_print_data
#' @export
obj_print_data.timespan <- function(x, ...) {
  if (!length(x)) return(invisible(x))
  cat(format_vector(format(printed_elements(x), ...)), "\n")
  invisible(x)
}



#' @importFrom vctrs obj_print_footer
#' @export
obj_print_footer.timespan <- function(x, ...) {
  l <- length(x) - getOption("max.print")
  if (l > 0)
    cat(sprintf("[ reached getOption(\"max.print\") -- omitted %.f entries ]\n", l))

  invisible(x)
}



#' Identical timespans
#'
#' [unique()], [duplicated()], [match()], `%in%`, [vctrs::vec_equal()] and the
#' joins and `distinct()` of dplyr find timespans that are identical records:
#' the same fields, offsets and inclusivity at both bounds, and the same open
#' end.  That is not what `==` asks.  `==` asks whether the intervals are the
#' same, for every time their partial bounds can denote, so it can be `NA`,
#' and two records written differently can be equal intervals:
#' `timespan("2019", "2020")` and `timespan("2019-01-01T00:00:00",
#' "2020-01-01T00:00:00")` are `==` but not duplicates.  A missing timespan is a
#' duplicate of another missing timespan.
#'
#' @param x A `timespan` vector.
#' @param ... Not used.
#' @return For `vec_proxy_equal()`, a character vector with one key for each
#'   timespan, `NA` for a missing one; for `mtfrm()`, the same keys, which
#'   [match()] compares.
#'
#' @examples
#' x <- c(as.timespan("2019"), timespan("2019-01-01T00:00:00", "2020-01-01T00:00:00"))
#' x[1] == x[2]
#' duplicated(c(x, x[1]))
#'
#' @name timespan_identity
NULL

#' @rdname timespan_identity
#' @importFrom vctrs vec_proxy_equal
#' @export
vec_proxy_equal.timespan <- function(x, ...) {
  timespan_key(x)
}

#' @rdname timespan_identity
#' @export
mtfrm.timespan <- function(x) {
  timespan_key(x)
}

# One string for each timespan that differs exactly where the records do: each
# number written in full binary precision ("%a"), and `NA` for a missing
# timespan.
timespan_key <- function(x) {
  values <- timespan_values(x)
  text <- ifelse(is.na(values), "NA", sprintf("%a", values))
  dim(text) <- dim(values)
  key <- apply(cbind(text, vctrs::field(x, "tmspn_open_end")), 1, paste, collapse = "|")
  key <- as.character(key)
  key[is.na(x)] <- NA_character_
  key
}

# The array of each timespan as one row of numbers, the fields of the start
# and then of the end (`year_lb`, ..., `inclusive_ub`), with -0 read as 0, as
# a UTC offset written "-00:00" is
timespan_values <- function(x) {
  arr <- vctrs::field(x, "tmspn_arr")
  values <- matrix(arr, nrow = dim(arr)[[1L]], ncol = prod(dim(arr)[2:3])) + 0
  colnames(values) <- paste(
    rep(dimnames(arr)[[2L]], times = dim(arr)[[3L]]),
    rep(dimnames(arr)[[3L]], each = dim(arr)[[2L]]),
    sep = "_"
  )
  values
}
