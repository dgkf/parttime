#' @importFrom methods setClass
methods::setClass("partial_time")



#' Create a parttime object
#'
#' @details
#' A `parttime` object (short for its class name, `partial_time`), is a vector
#' representation of a numeric matrix containing rows for each vector element
#' and a column for each datetime field.
#'
#' To inspect the internal representation of a `partial_time` class vector, you
#' can use `vctrs::field(<pttm>, "pttm_mat")`.
#'
#' @param year numeric vector to use for partial time year component
#' @param month numeric vector to use for partial time month component
#' @param day numeric vector to use for partial time day component
#' @param hour numeric vector to use for partial time hour component
#' @param min numeric vector to use for partial time min component
#' @param sec numeric vector to use for partial time sec component
#' @param tzhour numeric vector to use for partial time tzhour component, the
#'   UTC offset in hours.  The default is the assumed offset, which is UTC
#'   unless the option `parttime.assume_tz_offset` says otherwise; see
#'   [parttime_options].
#'
#' @return A `partial_time` object. See Details section for further information.
#'
#' @examples
#' parttime(2019)
#'
#' @export
parttime <- function(
  year = NA, month = NA, day = NA, hour = NA, min = NA, sec = NA,
  tzhour = assumed_tz_offset() / 60
) {
  # handle special case when no arguments are provided
  args <- as.list(sys.call()[-1])
  if (!length(args)) return(parttime(NA)[0])

  fields <- vctrs::vec_recycle_common(year, month, day, hour, min, sec, tzhour)
  names(fields) <- names(formals())

  l <- length(fields[[1]])
  as.parttime(matrix(
    unlist(lapply(fields, as.numeric)),
    ncol = length(fields),
    dimnames = list(rep(NA_character_, l), names(fields))
  ))
}



# A partial time holding a field matrix that is already in the form
# `as_field_matrix()` gives.
new_partial_time <- function(fields) {
  vctrs::new_rcrd(fields = list(pttm_mat = fields), class = "partial_time")
}



# The field matrix of a partial time from a matrix a caller supplies: numbers
# stored as doubles, in exactly the columns of `datetime_parts`, which are
# found by name and put in that order.
as_field_matrix <- function(x) {
  if (!is.numeric(x)) {
    stop(
      "A matrix cast to a partial_time must be numeric, and this one is ",
      typeof(x), ".",
      call. = FALSE
    )
  }

  cols <- colnames(x)
  absent <- setdiff(datetime_parts, cols)
  repeated <- unique(cols[duplicated(cols)])
  extra <- setdiff(cols, datetime_parts)
  problems <- if (is.null(cols)) {
    "its columns are not named"
  } else {
    c(
      if (length(absent)) paste0("it has no ", spoken_list(absent, quote = TRUE)),
      if (length(repeated)) {
        paste0("it has more than one ", spoken_list(repeated, quote = TRUE))
      },
      if (length(extra)) {
        paste0("it has ", spoken_list(extra, quote = TRUE), ", which is not a field")
      }
    )
  }
  if (length(problems)) {
    stop(
      "A matrix cast to a partial_time has one named column for each of ",
      spoken_list(datetime_parts, quote = TRUE), ", in any order, but ",
      paste(problems, collapse = "; "), ".",
      call. = FALSE
    )
  }

  x <- x[, datetime_parts, drop = FALSE]
  storage.mode(x) <- "double"
  x
}
