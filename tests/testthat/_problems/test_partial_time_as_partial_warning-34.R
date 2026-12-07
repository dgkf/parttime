# Extracted from test_partial_time_as_partial_warning.R:34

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
cases <- rbind(
    data.frame(text = "2019-03-04", missing = "\"hour\", \"min\" and \"sec\"", seconds = 0),
    data.frame(text = "2019-03-04T10", missing = "\"min\" and \"sec\"", seconds = 10 * 3600),
    data.frame(text = "2019-03-04T10:30", missing = "\"sec\"", seconds = 10 * 3600 + 30 * 60)
  )
for (name in names(instant_conversions)) {
    for (i in seq_len(nrow(cases))) {
      x <- as.parttime(cases$text[i])
      expect_warning(
        out <- instant_conversions[[name]](x),
        paste0("missing ", cases$missing[i], " (1 of 1 values)"),
        fixed = TRUE,
        info = paste(name, cases$text[i])
      )
      expect_identical(out, midnight_2019_03_04 + cases$seconds[i], info = paste(name, cases$text[i]))
    }
  }
