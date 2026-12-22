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
#' @importFrom lubridate days_in_month leap_year
#'
normalize_month_day <- function(x) {
  month_days <- lubridate::days_in_month(vctrs::field(x, "pttm_mat")[, "month"])
  # February of an unknown year may be in a leap year, so it has 29 days
  year <- vctrs::field(x, "pttm_mat")[, "year"]
  leap_febs <- which(
    (is.na(year) | lubridate::leap_year(year)) &
    vctrs::field(x, "pttm_mat")[, "month"] == 2)

  month_days[leap_febs] <- month_days[leap_febs] + 1
  exceeded <- which(vctrs::field(x, "pttm_mat")[, "day"] > month_days)
  vctrs::field(x, "pttm_mat")[exceeded, "day"] <- month_days[exceeded]
  x
}
