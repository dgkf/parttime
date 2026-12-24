`%|NA|%` <- function(lhs, rhs) ifelse(is.na(lhs), rhs, lhs)



datetime_parts <- c(
  "year",
  "month",
  "day",
  "hour",
  "min",
  "sec",
  "tzhour"
)



# Convert a UTC offset in hours to whole minutes.
offset_minutes <- function(tzhour) {
  round(tzhour * 60)
}



wrap <- function(..., .strwrap = list()) {
  text <- paste0(...)
  leading_ws <- gsub("^(\\s*).*", "\\1", text)
  trailing_ws <- gsub(".*(\\s*)$", "\\1", text)
  strwrap_args <- append(list(text), .strwrap)
  paste0(
    leading_ws,
    paste0(collapse = "\n", do.call(strwrap, strwrap_args), trailing_ws)
  )
}



wrap_vec <- function(vec, indent = 0L,
    width = getOption("width", 80L) - indent) {

  vec <- as.character(vec)
  n_nchar <- max(nchar(vec) + 2L, 0L)
  n_out <- format(vec, width = n_nchar)

  # add newlines to items before overflowing width
  n_end  <- (seq_along(n_out) %% max(1L, width %/% n_nchar)) == 0L
  n_end[[length(n_out)]] <- FALSE # never newline on last item
  n_out[n_end] <- paste0(n_out[n_end], "\n")

  # add indentation
  n_start <- c(TRUE, utils::head(n_end, -1))
  n_out[n_start] <- paste0(strrep(" ", indent), n_out[n_start])

  paste0(n_out, collapse = "")
}



matrix_field_cond <- function(x, includes, excludes) {
  inc <- apply(!is.na(x[, includes, drop = FALSE]), 1L, all)
  exc <- apply(is.na(x[, excludes, drop = FALSE]), 1L, all)
  inc & exc
}



# Warn, with the class `class` (see signal_parttime()), of the rows of `x`
# that record every field of `includes` and none of `excludes`, which a
# partial time holds only in part.  `kept` says what is kept of them.
warn_repr_data_loss <- function(x, includes, excludes, class, kept = NULL) {
  inc <- apply(!is.na(x[, includes, drop = FALSE]), 1L, all)
  exc <- apply(is.na(x[, excludes, drop = FALSE]), 1L, all)
  if (!any(inc & exc)) return()

  signal_parttime(wrap(
    "Date strings ",
    if (length(includes)) paste0("including ", spoken_list(includes), " "),
    if (length(includes) && length(excludes)) "and ",
    if (length(excludes)) paste0("excluding ", spoken_list(excludes), " "),
    "can not be fully represented",
    if (length(kept)) paste0("; ", kept),
    ". To avoid loss of datetime resolution, such partial ",
    "dates are best represented as timespans. See `?timespan`."
  ), class)
}



# Warn when a conversion needs a field that a value does not record.  `...`
# names the fields the conversion reads, and every field when empty; `skip`
# marks values that the conversion reads without them.  A value
# that records nothing converts to `NA` as any missing value does, and is not
# reported.  The warning carries the call of the conversion, not this one.
warn_partial <- function(x, ..., skip = FALSE) {
  fields <- c(...)
  if (!length(fields)) fields <- datetime_parts

  unknown <- is.na(vctrs::field(x, "pttm_mat")[, fields, drop = FALSE])
  partial <- !is.na(x) & !skip & rowSums(unknown) > 0
  if (!any(partial)) return(invisible(NULL))

  lacking <- fields[colSums(unknown[partial, , drop = FALSE]) > 0]
  warning(simpleWarning(
    wrap(
      "Converting a partial_time that is missing ",
      spoken_list(lacking, quote = TRUE),
      sprintf(" (%.f of %.f values). ", sum(partial), length(partial)),
      "A missing hour, minute or second is read as zero, and a value with no ",
      "year, month, day or UTC offset converts to NA. To choose the missing ",
      "values, and to avoid this warning, use `impute_time()` before ",
      "converting."
    ),
    call = sys.call(-1L)
  ))
}



spoken_list <- function(x, quote = FALSE, oxford = FALSE) {
  if (identical(quote, FALSE)) quote <- ""
  else if (isTRUE(quote)) quote <- "\""

  paste0(
    if (length(x) > 1) paste0(quote, x[-length(x)], quote, collapse = ", "),
    if (length(x) > 1 && oxford) ",",
    if (length(x) > 1) " and ",
    paste0(quote, x[length(x)], quote))
}



#' @importFrom utils head tail
#' @importFrom crayon col_nchar col_align
format_vector <- function(x) {
  xtrunc <- utils::head(x, getOption("max.print"))

  indxs <- paste0("[", seq_along(xtrunc), "]")
  max_indx_chr <- nchar(utils::tail(indxs, 1))
  x <- paste0(' ', x)

  max_chr <- max(crayon::col_nchar(x), 0, na.rm = TRUE)
  x <- crayon::col_align(x, max_chr)

  n_per_row <- max((getOption("width", 80) - max_indx_chr) %/% max_chr, 1)
  last_in_row_indx <-  seq_len((length(xtrunc) - 1) %/% n_per_row) * n_per_row
  first_in_row_indx <- seq(1, length(xtrunc), n_per_row)

  x[last_in_row_indx] <- paste0(x[last_in_row_indx], "\n")
  x[first_in_row_indx] <- sprintf(sprintf("%%%ds%%s", max_indx_chr),
    indxs[first_in_row_indx],
    x[first_in_row_indx])

  paste(x, collapse = "")
}



#' Similar to matrix and array `[` behavior, but allows for providing a numeric
#' vector of dimensions to drop
#'
#' @param x array or matrix to extract from
#' @param ... pased to \code{[}
#' @param drop whether to drop dimensions, a logical or numeric vector of
#'   dimensions to drop
#' @param envir environment in which to evaluate \code{[} call
#'
#' @keywords internal
#'
extract <- function(x, ..., drop = TRUE, envir = parent.frame()) {
  args <- as.list(match.call())[-1]
  args <- args[names(args) == ""]

  if (is.logical(drop)) {
    if (length(drop) == 1)
      return(do.call("[", append(append(list(x), args), list(drop = drop)), envir = envir))
    else if (length(drop) == length(dim(x)))
      drop <- which(drop)
  }

  if (!is.numeric(drop))
    stop("argument `drop` must be either logical of length 1 or numeric")

  x <- do.call("[", append(append(list(x), args), list(drop = FALSE)), envir = envir)
  drop <- 1:length(dim(x)) %in% drop & dim(x) == 1
  dimnames_keep <- dimnames(x)[!drop]
  dim(x) <- dim(x)[!drop]
  dimnames(x) <- dimnames_keep
  x
}



#' shorthand for converting dimnames to indices, for easier column subtraction
#'
#' @param x an object with dimnames<- defined
#' @param dim the dimension to index
#' @param ... names selected by which
#'
#' @keywords internal
#'
.i <- function(x, dim, ...) {
  which(dimnames(x)[[dim]] %in% c(...))
}



# Stop with a classed error unless `x` is a single TRUE or FALSE.
assert_flag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop(errorCondition(
      paste0("`", arg, "` must be TRUE or FALSE."),
      class = c("parttime_invalid_argument", "parttime_error")
    ))
  }
  invisible(x)
}
