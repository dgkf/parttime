# Extracted from test_partial_time_as_partial_warning.R:111

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "parttime", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
instant_conversions <- list(
  as.POSIXct = function(x, ...) as.numeric(as.POSIXct(x, ...)),
  as.POSIXlt = function(x, ...) as.numeric(as.POSIXct(as.POSIXlt(x, ...))),
  as.double = function(x, ...) as.double(x, ...),
  as.numeric = function(x, ...) as.numeric(x, ...)
)
midnight_2019_03_04 <- 17959 * 86400
fields_of <- function(x) {
  m <- vctrs::field(x, "pttm_mat")
  rownames(m) <- NULL
  m
}

# test -------------------------------------------------------------------------
withr::local_options(parttime.assume_tz_offset = 0)
x <- as.parttime(c("2019", "2019-03-04T10:30:15", NA, "2019-03-04T10", "2019-03"))
cnd <- expect_warning(as.POSIXct(x))
expect_match(
    conditionMessage(cnd),
    "missing \"month\", \"day\", \"hour\", \"min\" and \"sec\" (3 of 5 values)",
    fixed = TRUE
  )
