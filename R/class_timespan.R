#' @importFrom methods setClass
methods::setClass("timespan")



#' Create a partial timespan object
#'
#' @details
#' Partial timespans are vector representations of an array of (possibly
#' missing) datetime fields. They represent timespans while accounting for the
#' possibility that their start and end might not be fully known. The start and
#' end are represented similarly to `partial_time` objects, and represent a
#' lower and upper bound for the timespan, and may be either inclusive or
#' exclusive.
#'
#' Internally, `timespan` objects are represented as a three-dimensional
#' array of partial time fields, with an added column representing whether each
#' time is inclusive or exclusive. You may inspect this representation using
#' `vctrs::field(<tmspn>, "tmspn_arr")`. A second field,
#' `vctrs::field(<tmspn>, "tmspn_open_end")`, says for each timespan whether its
#' end stands for no bound at all. It is `TRUE` only for the timespan of a
#' `partial_time` whose year is unknown, which can be any year: its end is
#' written in the last four-digit year that has its date, and compares as
#' later than any time. An end given explicitly is never open, whatever its
#' year.
#'
#' A timespan whose end is before its start is an error. The two are compared
#' as partial times are compared with `<`, so the end is before the start only
#' when that holds for every time the two values can denote:
#' `timespan("2020", "2019")` is refused, while `timespan("2019-06", "2019")`
#' is kept, because a time in 2019 can be after one in June 2019. A timespan
#' with a missing start or end is kept, as is one whose start and end are the
#' same time.
#'
#' @param start vector of datetime objects to start timespans
#' @param end vector of datetime objects to end timespans
#' @param inclusive whether each timespan includes its start and its end.
#'   Either a logical vector of length two, the start and then the end, which
#'   is used for every timespan; or a logical matrix with two columns, the
#'   start and then the end, and one row for each timespan (a matrix of one row
#'   is used for every timespan). Missing values are not allowed.
#'
#' @return A `timespan` object. See Details for further information.
#'
#' @examples
#' timespan("2019", "2020")
#'
#' # one row of `inclusive` for each timespan
#' timespan(
#'   c("2019", "2020"),
#'   c("2020", "2021"),
#'   inclusive = rbind(c(TRUE, FALSE), c(TRUE, TRUE))
#' )
#'
#' @export
timespan <- function(start, end, inclusive = c(TRUE, FALSE)) {
  common_size <- vctrs::vec_size_common(start, end)
  inclusive <- timespan_inclusive(inclusive, common_size)

  start <- as.parttime(start)
  start <- vctrs::vec_recycle(start, common_size)

  end <- as.parttime(end)
  end <- vctrs::vec_recycle(end, common_size)

  # `definitely()` is `FALSE` for an end that only may be before its start and
  # `NA` beside a missing value, so `which()` keeps neither
  backwards <- which(definitely(end < start))
  if (length(backwards) > 0L) {
    first <- backwards[[1L]]
    stop(
      "`end` is before `start` in ", length(backwards), " of ", common_size,
      " timespans. The first is element ", first, ", from ",
      crayon::strip_style(format(start[first])), " to ",
      crayon::strip_style(format(end[first])), "."
    )
  }

  new_timespan(start, end, inclusive)
}



#' Build a timespan from its parts, without checking them
#'
#' @param start,end `partial_time` vectors of the same length
#' @param inclusive a logical matrix with a row for each timespan and two
#'   columns, the start and then the end
#' @param open_end whether each end stands for no bound at all, as the end of
#'   a value whose year is unknown does (see `open_ends()`)
#' @return A `timespan` vector
#' @noRd
new_timespan <- function(start, end, inclusive, open_end = FALSE) {
  xdim <- dim(vctrs::field(start, "pttm_mat"))
  xdimnames <- dimnames(vctrs::field(start, "pttm_mat"))

  arr <- array(
      c(
        vctrs::field(start, "pttm_mat"),
        inclusive[, 1],
        vctrs::field(end, "pttm_mat"),
        inclusive[, 2]
      ),
      dim = c(xdim[[1]], xdim[[2]] + 1, 2),
      dimnames = list(
        xdimnames[[1]],
        c(xdimnames[[2]], "inclusive"),
        c("lb", "ub")
      )
    )
  build_timespan(arr, open_end)
}

# A timespan from its array and whether each end is open; see `timespan()`
# for the two fields.
build_timespan <- function(arr, open_end = FALSE) {
  vctrs::new_rcrd(
    fields = list(
      tmspn_arr = arr,
      tmspn_open_end = rep_len(as.logical(open_end), dim(arr)[[1L]])
    ),
    class = "timespan"
  )
}



#' Check `inclusive` and give it one row for each timespan
#'
#' @param inclusive as for [timespan()]
#' @param size the number of timespans
#' @return A logical matrix of `size` rows and two columns, the start and then
#'   the end
#' @noRd
timespan_inclusive <- function(inclusive, size) {
  if (!is.logical(inclusive) || anyNA(inclusive)) {
    stop("`inclusive` must be `TRUE` or `FALSE`, with no missing value.")
  }

  if (is.matrix(inclusive)) {
    if (ncol(inclusive) != 2 || !nrow(inclusive) %in% c(1L, size)) {
      stop(
        "A matrix `inclusive` must have two columns, the start and then the ",
        "end, and one row for each of the ", size, " timespans (or one row). ",
        "It has ", nrow(inclusive), " rows and ", ncol(inclusive), " columns."
      )
    }
  } else {
    if (!is.null(dim(inclusive)) || length(inclusive) != 2) {
      stop(
        "`inclusive` must be two values, the start and then the end, or a ",
        "matrix with two columns and one row for each timespan. It is ",
        if (is.null(dim(inclusive))) {
          paste("a vector of length", length(inclusive))
        } else {
          paste("an array of", length(dim(inclusive)), "dimensions")
        },
        "."
      )
    }
    inclusive <- matrix(inclusive, nrow = 1)
  }

  # vctrs recycles a matrix by its rows
  vctrs::vec_recycle(unname(inclusive), size)
}
