#' The datetime components a partial_time carries
#'
#' Taken from the object rather than restated as a second list, so the two
#' cannot drift apart.
#'
#' @param x a partial_time object
#' @return A character vector of component names.
#' @noRd
partial_time_components <- function(x) {
  colnames(vctrs::field(x, "pttm_mat"))
}



#' Test whether a partial_time object is incomplete
#'
#' @details
#' A component given in `...` is read in one of two ways. A bare name that is
#' the name of a component, such as `month`, is that component. Anything else
#' is evaluated and must give a character vector of component names, so a
#' literal `"month"`, a variable holding it and a call such as
#' `c("year", "month")` all work.
#'
#' A bare component name is ambiguous, and an error, when a variable of that
#' name holds a character value that names another component: with
#' `month <- "day"`, `has_partial(x, month)` could mean either. Write
#' `"month"` in quotes for the component, or pass the variable through
#' `components`, which is always evaluated. A name that is unbound, bound to
#' something that is not character (such as the lubridate function `month()`)
#' or bound to its own name is the component.
#'
#' @param x a partial_time object to test for incompleteness
#' @param ... the components to test: bare component names, or expressions
#'   that give a character vector of component names. See Details. When any
#'   are given they are used in place of `components`.
#' @param components a character vector of the components to test. Defaults
#'   to every component the object carries.
#'
#' @return A logical vector indicating whether each element of a `partial_time`
#'   has any missing datetime fields.
#'
#' @examples
#' has_partial(as.parttime(c("2015", "2015-04-13T10:30:15")))
#' has_partial(as.parttime("2015-04"), "year", "month")
#' has_partial(as.parttime("2015-04"), day)
#'
#' comp <- c("year", "day")
#' has_partial(as.parttime("2015-04"), comp)
#'
#' @export
has_partial <- function(x, ..., components = NULL) {
  available <- partial_time_components(x)

  exprs <- as.list(substitute(list(...)))[-1]
  if (length(exprs)) {
    given <- vector("list", length(exprs))
    for (i in seq_along(exprs)) {
      # `...elt()` evaluates the argument where it was written, which the
      # expression alone would not do for a call passed on by another function
      value <- tryCatch(...elt(i), error = identity)

      if (is.symbol(exprs[[i]]) && as.character(exprs[[i]]) %in% available) {
        name <- as.character(exprs[[i]])
        # an unbound name gives an error here and a function is not character
        names_another <- is.character(value) &&
          length(setdiff(intersect(value, available), name)) > 0
        if (names_another) {
          stop(sprintf(
            paste0(
              "`%s` in `...` is ambiguous: it is the name of a component, and ",
              "a variable of that name holds %s. Write \"%s\" in quotes for ",
              "the component, or pass the variable as `components = %s`."
            ),
            name,
            paste0("\"", value, "\"", collapse = ", "),
            name,
            name
          ))
        }
        value <- name
      }

      if (!is.character(value)) {
        stop(sprintf(
          paste0(
            "`%s` in `...` must be a component of a partial_time (%s) as a ",
            "bare name, or give a character vector of them. It gave %s."
          ),
          paste(deparse(exprs[[i]]), collapse = " "),
          paste(available, collapse = ", "),
          if (inherits(value, "error")) {
            paste("an error:", conditionMessage(value))
          } else {
            paste("a", class(value)[1])
          }
        ))
      }
      given[[i]] <- value
    }
    components <- unlist(given, use.names = FALSE)
  }

  if (is.null(components)) components <- available

  unknown <- setdiff(components, available)
  if (length(unknown)) {
    stop(sprintf(
      "`components` must name components of a partial_time (%s), not %s.",
      paste(available, collapse = ", "),
      paste(unknown, collapse = ", ")
    ))
  }

  apply(
    vctrs::field(x, "pttm_mat")[, components, drop = FALSE],
    1,
    function(row) any(is.na(row))
  )
}



#' Test whether a partial_time object's date components are incomplete
#'
#' @inheritParams has_partial
#'
#' @return A logical vector indicating whether each element of a `partial_time`
#'   has any missing date fields.
#'
#' @examples
#' has_partial_date(as.parttime(c("2015-04", "2015-04-13")))
#'
#' @export
has_partial_date <- function(x) {
  has_partial(x, components = c("year", "month", "day", "tzhour"))
}



#' Test whether a partial_time object's time components are incomplete
#'
#' @inheritParams has_partial
#'
#' @return A logical vector indicating whether each element of a `partial_time`
#'   has any missing time fields.
#'
#' @examples
#' has_partial_time(as.parttime(c("2015-04-13", "2015-04-13T10:30:15")))
#'
#' @export
has_partial_time <- function(x) {
  has_partial(x, components = c("hour", "min", "sec", "tzhour"))
}
