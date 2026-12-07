# Extracted from test_missing_value_comp_ops.R:94

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "parttime", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
comparison_ops <- c("<", "<=", ">", ">=", "==", "!=")
missing_parttimes <- function() {
  assigned <- as.parttime("2015-04-13")
  assigned[1] <- NA

  list(
    "parttime(NA)" = parttime(NA),
    "as.parttime(NA)" = as.parttime(NA),
    "as.parttime(NA_character_)" = as.parttime(NA_character_),
    "an offset alone" = parttime(tzhour = 2),
    "assigned NA" = assigned,
    "NA inside a vector" = as.parttime(c("2015-04-13", NA, "2016"))[2]
  )
}
plain <- function(x) {
  crayon::strip_style(format(x, quote = FALSE))
}

# test -------------------------------------------------------------------------
withr::local_options(parttime.assume_tz_offset = 0)
none <- as.parttime(character(0))
expect_identical(as.logical(none == none), logical(0))
