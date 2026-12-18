#' Options that parttime reads
#'
#' @description
#' parttime reads two options.  Neither is set when the package loads: an
#' option that is unset takes the default given here.
#'
#' @section `parttime.assume_tz_offset`:
#' The UTC offset given to a value that was recorded without one, such as
#' `"2019-07-01T10:00"`.  The default is UTC, so that a script gives the same
#' result on every computer, whatever time zone it is run in.
#'
#' The offset is assumed when a value is made (by [as.parttime()] or
#' [parttime()]), so changing the option does not change values that already
#' exist.  A value that was recorded with an offset keeps it.
#'
#' The option takes one of:
#'
#' * unset (`NULL`), `0`, `"UTC"` or `"GMT"`: assume UTC.
#' * a number: a fixed offset in minutes, such as `-240` for four hours behind
#'   UTC.
#' * text of the form `"+HHMM"` or `"-HHMM"`: a fixed offset, such as
#'   `"+0530"`.  The sign and a leading zero may be left out.
#' * `NA`: assume nothing.  The offset stays unknown, so two such values a few
#'   hours apart cannot be put in order, and the value does not convert to a
#'   `POSIXct`.
#'
#' The size of the offset is not checked, only that the minutes of the text
#' form are below 60.
#'
#' A time zone name such as `"America/New_York"` is an error.  One offset per
#' value cannot follow a zone through its clock changes, and a partial value
#' may span one.  Handling of time zones, including local time and the
#' uncertainty of an offset that was not recorded, is planned for a later
#' version.
#'
#' @section `parttime.print_verbose`:
#' `TRUE` or `FALSE` (the default): whether a value is printed with the fields
#' that are unknown, shown as `?`, where they are otherwise left out.
#'
#' @examples
#' as.parttime("2019-07-01T10:00") < as.parttime("2019-07-01T11:00+02:00")
#'
#' # a fixed offset, with the option restored afterwards
#' old <- options(parttime.assume_tz_offset = "+0200")
#' as.parttime("2019-07-01T10:00") < as.parttime("2019-07-01T11:00+02:00")
#' options(old)
#'
#' @name parttime_options
#' @aliases parttime.assume_tz_offset parttime.print_verbose
NULL



# The offset, in minutes, assumed for a value recorded without one: `NA` when
# none is to be assumed.  An unset option is UTC.
assumed_tz_offset <- function() {
  opt <- getOption("parttime.assume_tz_offset")
  if (is.null(opt)) return(0)

  what <- "The option `parttime.assume_tz_offset`"
  one_value <- is.atomic(opt) && length(opt) == 1
  if (!one_value || !(is.numeric(opt) || is.character(opt) || is.na(opt))) {
    stop(
      what, " must be one number of minutes, one \"+HHMM\" offset or NA. ",
      "See `?parttime_options`."
    )
  }

  if (is.na(opt)) return(NA_real_)
  if (is.numeric(opt)) {
    if (!is.finite(opt)) stop(what, " must be a finite number of minutes.")
    return(as.numeric(opt))
  }
  if (opt %in% c("UTC", "GMT")) return(0)

  # three or four digits, of which the last two are minutes
  if (!grepl("^[+-]?[0-9]{1,2}[0-5][0-9]$", opt)) {
    stop(
      what, " is \"", opt, "\", which is not \"UTC\", \"GMT\" or a \"+HHMM\" ",
      "offset. A time zone name is not supported. See `?parttime_options`."
    )
  }

  interpret_tz(opt)
}
