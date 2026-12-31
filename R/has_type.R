#' Check that x Has the Correct Type
#'
#' Check that `x` has the correct type, also allowing 'types' `numeric` and
#' `factor`.
#'
#' @inheritParams is_logical x
#' @inheritParams warn_invalid arg call
#' @param type [character string][is_character()] indicating the desired type of
#' `x`, see 'Details'.
#' @param factors_are_integer `TRUE` or `FALSE`: allow [factor]s in `x` if
#' `type` is [integer]?
#'
#' @details
#' `type` is used in the sense of [typeof()], with additional 'types' `numeric`
#' (`TRUE` for `x` of [type][typeof()] [integer] or [double]) and `factor`
#' (`TRUE` for [factor]s). In addition, `has_type(x, type = "integer", ...)`
#' only returns `TRUE` for [factor]s if `factors_are_integer` is `TRUE`.
#'
#' @returns
#' `TRUE` or `FALSE`
#'
#' @family
#' collections of checks on type
#'
#' @examples
#' has_type(x = 3L, type = "integer") # TRUE
#' has_type(x = 3L, type = "numeric") # TRUE
#' has_type(x = 3L, type = "double") # FALSE: 'integer' instead of 'double'
#' has_type(x = 3.2, type = "double") # TRUE
#' has_type(x = 3.2, type = "numeric") # TRUE
#'
#' has_type(x = factor(3L), type = "factor") # TRUE
#' has_type(x = factor(3L), factors_are_integer = TRUE, type = "integer") # TRUE
#' has_type(x = factor(3L), factors_are_integer = FALSE, type = "integer") # FALSE
#'
#' has_type(x = list(3L, 3.2), type = "list") # TRUE
#'
#' @export
has_type <- function(x,
                     type,
                     factors_are_integer = FALSE,
                     arg = "x",
                     call = match.call()) {
  stopifnot(is.character(type), length(type) == 1L, !is.na(type),
            isFALSE(factors_are_integer) || isTRUE(factors_are_integer))

  typeof_x <- typeof(x)
  describe_type_x <- paste0("has type ", paste_quoted(typeof_x))
  desired_type <- paste_quoted(type)

  if(is.numeric(x)) {
    describe_type_x <- paste0("is numeric with type ", paste_quoted(typeof_x))
  } else {
    if(!factors_are_integer && is.factor(x)) {
      describe_type_x <- "is a factor"
      desired_type <- paste0("having type ", paste_quoted(type))
    }
  }

  res <- type %in% typeof_x

  if(type == "factor") {
    res <- is.factor(x)
    desired_type <- "being a factor"
  } else {
    if(type == "numeric") {
      res <- is.numeric(x)
      desired_type <- "being 'numeric'"
    } else {
      if(!factors_are_integer && type == "integer") {
        res <- is.integer(x) && !is.factor(x)
        desired_type <- paste0(desired_type, " but not being a factor")
      }
    }
  }

  if(!res) {
    warn_invalid(x = x,
                 arg = arg,
                 text = paste0(describe_type_x, " instead of ", desired_type),
                 call = call)
  }

  res
}
