# The fields of a partial_time as a matrix without names, one row per element.
# Row names are an internal detail that the tests do not depend on.
field_matrix <- function(x) {
  unname(vctrs::field(x, "pttm_mat"))
}

year_field <- function(x) {
  field_matrix(x)[, 1]
}
