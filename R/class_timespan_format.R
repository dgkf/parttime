#' @export
#' @importFrom pillar style_subtle style_na
format.timespan <- function(x, ..., quote = TRUE,
    verbose = getOption("parttime.print_verbose", FALSE)) {

  x_str <- vector("character", length(x))
  x_str[] <- pillar::style_na('NA')

  xna <- is.na(x)
  x_nna <- x[!xna]
  x_mat <- vctrs::field(x_nna, "tmspn_arr")
  inc <- .i(x_mat, 2, "inclusive")

  x_str[!xna] <- sprintf("%s%s %s %s%s",
    pillar::style_subtle(ifelse(x_mat[, "inclusive", 1], "[", "(")),
    format_bound(extract(x_mat, , -inc, "lb", drop = 3), verbose = verbose, ...),
    pillar::style_subtle("\u2014"),
    format_bound(extract(x_mat, , -inc, "ub", drop = 3), verbose = verbose, ...),
    pillar::style_subtle(ifelse(x_mat[, "inclusive", 2], "]", ")"))
  )

  x_str
}



# The text of one bound of each timespan.  A bound with no date or time field
# is open, and is written `..`, as ISO 8601-2 writes an open end.
format_bound <- function(m, ...) {
  dt <- colnames(m) != "tzhour"
  open <- rowSums(!is.na(m[, dt, drop = FALSE])) == 0L
  out <- rep("..", nrow(m))
  if (any(!open)) out[!open] <- format_field_matrix(m[!open, , drop = FALSE], ...)
  out
}
