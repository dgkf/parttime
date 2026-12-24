# The fields of a partial time, in the order its matrix holds them.
field_names <- c("year", "month", "day", "hour", "min", "sec", "tzhour")

# The fields of a partial time without the row names of the matrix that holds
# them, which differ with the way a value was made.
fields_of <- function(x) {
  m <- vctrs::field(x, "pttm_mat")
  rownames(m) <- NULL
  m
}

# A condition message as one line.  The package wraps its messages to the
# console width, so the line breaks fall where the width puts them.
one_line <- function(text) gsub("\\s+", " ", text)

# The value of `expr`, which must raise the warning that an unknown year was
# imputed with its placeholder exactly once
with_placeholder_year <- function(expr) {
  seen <- new.env(parent = emptyenv())
  seen$n <- 0L
  out <- withCallingHandlers(
    expr,
    parttime_impute_unknown_year = function(w) count_and_muffle(w, seen)
  )
  testthat::expect_identical(seen$n, 1L)
  out
}

count_and_muffle <- function(w, seen) {
  seen$n <- seen$n + 1L
  invokeRestart("muffleWarning")
}

# the first class of each warning `expr` raises, in order
warning_classes <- function(expr) {
  seen <- new.env(parent = emptyenv())
  seen$classes <- character(0)
  withCallingHandlers(expr, warning = function(w) record_class(w, seen))
  seen$classes
}

record_class <- function(w, seen) {
  seen$classes <- c(seen$classes, class(w)[[1L]])
  invokeRestart("muffleWarning")
}
