#' Check that x has the Correct Type
#'
#' @param type [character][is_character()] string indicating the desired type of
#' `x`, see 'Details'
#' @param factors_are_integer `TRUE` or `FALSE`: allow [factor]s in `x` if
#' `type` is [integer]?
#' @inheritParams is_logical x warn arg call
#'
#' @details
#' `type` is used in the sense of [typeof()], with the following changes:
#'
#' - `is_type(x, type = "numeric", ...)` returns `TRUE` if `x` is of
#'   [type][typeof()] [integer] or [double]
#' - `is_type(x, type = "factor", ...)` returns `TRUE` if `x` is a [factor]
#' - `is_type(x, type = "integer", ...)` only returns `TRUE` for [factor]s if
#'   `factors_are_integer` is `TRUE`
#'
#' @returns
#' `TRUE` or `FALSE`
#'
#' @export
is_type <- function(x,
                    type,
                    factors_are_integer = FALSE,
                    warn = TRUE,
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

  if(!res && warn) {
    .warn_FALSE(x = x,
                arg = arg,
                text = paste0(describe_type_x, " instead of ", desired_type),
                call = call)
  }

  res
}
