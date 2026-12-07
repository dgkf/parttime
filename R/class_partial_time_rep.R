# `times`, `each` and `length.out` mean what they do in `base::rep()`, which
# works out the positions to take.
#' @export
rep.partial_time <- function(x, ...) {
  x[rep(seq_along(x), ...)]
}
