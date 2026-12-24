#' Normalize days in month back to day limit for a given month
#'
#' @param x a vector of parttime objects with days which may exceed viable days
#'   of month
#'
#' @return a vector of `partial_time` objects with normalized days of the month
#'
#' @examples
#' x <- as.parttime(c("2019", "2019-02", "2019-01-05", "2016-02", "2016-01-05"))
#' # a day written into the field matrix is not checked, which is how
#' # imputation leaves a day its month does not have
#' vctrs::field(x, "pttm_mat")[c(2, 4), "day"] <- 31
#' parttime:::normalize_month_day(x)
#'
normalize_month_day <- function(x) {
  last_day <- month_days(vctrs::field(x, "pttm_mat"))
  exceeded <- which(vctrs::field(x, "pttm_mat")[, "day"] > last_day)
  vctrs::field(x, "pttm_mat")[exceeded, "day"] <- last_day[exceeded]
  x
}
