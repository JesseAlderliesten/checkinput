.all_nonnegative <- function(x, warn = TRUE, arg = "x", call = match.call()) {
  res <- all(x >= 0, na.rm = TRUE)
  if(!res && warn) {
    .warn_FALSE(x = x, arg = arg, text = "contains negative numbers", call = call)
  }

  res
}

.all_positive <- function(x, warn = TRUE, arg = "x", call = match.call()) {
  res <- all(x > 0, na.rm = TRUE)
  if(!res && warn) {
    .warn_FALSE(x = x, arg = arg, text = "contains non-positive numbers", call = call)
  }

  res
}

# Useful to return `FALSE` for matrices with a single logical value
.dim_NULL <- function(x, warn = TRUE, arg = "x", call = match.call()) {
  dim_x <- dim(x)
  res <- is.null(dim_x)
  if(!res && warn) {
    .warn_FALSE(x = x,
                arg = arg,
                text = paste0("has dimensions ", deparse1(dim_x),
                              " instead of 'NULL'"),
                call = call)
  }

  res
}

.empty_OK <- function(x,
                      allow_empty = allow_empty,
                      warn = TRUE,
                      arg = "x",
                      call = match.call()) {
  res <- allow_empty || all(nzchar(x, keepNA = FALSE))
  if(!res && warn) {
    .warn_FALSE(x = x,
                arg = arg,
                text = paste0("contains empty characters while",
                              " 'allow_empty' is 'FALSE'"),
                call = call)
  }

  res
}

# Notes:
# - 'type = "numeric"' returns 'TRUE' for types 'integer' and 'double';
# - 'type = "factor"' returns 'TRUE' for factors
# - 'type = "integer"' returns 'TRUE' for factors if 'factors_are_integer' is
#   'TRUE'
.is_type <- function(x,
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

.length_OK <- function(x,
                       allow_vector = FALSE,
                       allow_zerolength = FALSE,
                       warn = TRUE,
                       arg = "x",
                       call = match.call()) {
  length_x <- length(x)

  res_p1 <- allow_zerolength || length_x > 0L
  if(!res_p1 && warn) {
    .warn_FALSE(x = x,
                arg = arg,
                text = paste0("has length '", length_x,
                              "' while 'allow_zerolength' is 'FALSE'"),
                call = call)
  }
  if(!res_p1) {
    return(FALSE)
  }

  res_p2 <- allow_vector || length_x <= 1L
  if(!res_p2 && warn) {
    .warn_FALSE(x = x,
                arg = arg,
                text = paste0("has length '", length_x, "' instead of ",
                              if(allow_zerolength) {"'0' or "}, "'1'"),
                call = call)
  }
  res_p2
}

# To do
# - make more efficient if both 'allow_NA' and 'allow_NaN' are 'FALSE': then
#   using 'is.na()' without 'is.nan()' is faster?
.NAs_OK <- function(x,
                    allow_NA = FALSE,
                    allow_NaN = FALSE,
                    warn = TRUE,
                    arg = "x",
                    call = match.call()) {
  if(is.double(x)) {
    is_nan_x <- is.nan(x)
    res_p2 <- allow_NaN || !any(is_nan_x)
    if(!res_p2 && warn) {
      .warn_FALSE(x = x,
                  arg = arg,
                  text = "contains 'NaN' while 'allow_NaN' is 'FALSE'",
                  call = call)
    }
    res_p1 <- allow_NA || !any(is.na(x) & !is_nan_x)
  } else {
    # 'is.language(x)' is 'TRUE' for 'x' of types 'language' and 'symbol'
    # (= type 'name'), created from 'deparse(x)', for which 'is.na(x)' throws
    # warnings like 'is.na() applied to non-(list or vector) of type 'language''
    if(is.language(x)) {
      res_p1 <- TRUE
      res_p2 <- TRUE
    } else {
      res_p1 <- allow_NA || !anyNA(x)
      res_p2 <- TRUE
    }
  }

  if(!res_p1 && warn) {
    .warn_FALSE(x = x,
                arg = arg,
                text = "contains 'NA' while 'allow_NA' is 'FALSE'",
                call = call)
  }

  res_p1 && res_p2
}

#' Explain Why Returning FALSE
#'
#' @param x The offending value.
#' @param text Object that can be coerced to a character string describing why
#' `FALSE` is returned. Will be included as last part of the [warning] that is
#' issued.
#'
#' @returns
#' A list containing the call that generated the invalid input, the value of the
#' invalid input, the name of the argument it was supplied to, and the value of
#' argument `text`, returned [invisibly][invisible()].
#'
#' @examples
#' h <- 3
#' is_character(allow_N = TRUE, x = h)
#' all_characters(allow_N = TRUE, x = h)
#'
#' k <- "a"
#' is_character(allow_N = NA, x = k)
#' all_characters(allow_N = NA, x = k)
#'
#' m <- NA
#' is_character(allow_zerolength = TRUE, allow_empty = h, x = m)
#'
#' @noRd
.warn_FALSE <- function(x, arg = "x", text = character(0), call = match.call()) {
  warning("Input ", paste_quoted(deparse1(x)), " to argument '",  arg, "' ",
          text, ".\nThis invalid input occurred in the call ",
          paste_quoted(deparse1(call)), call. = FALSE)
  invisible(list(x = x, arg = arg, text = text, call = call))
}
