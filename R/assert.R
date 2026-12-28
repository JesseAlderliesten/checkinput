.all_nonnegative <- function(x, warn = TRUE) {
  res <- all(x >= 0, na.rm = TRUE)
  if(!res && warn) {
    .warn_FALSE(x = x, text = "contains negative numbers")
  }

  res
}

.all_positive <- function(x, warn = TRUE) {
  res <- all(x > 0, na.rm = TRUE)
  if(!res && warn) {
    .warn_FALSE(x = x, text = "contains non-positive numbers")
  }

  res
}

# Useful to return `FALSE` for matrices with a single logical value
.dim_NULL <- function(x, warn = TRUE) {
  dim_x <- dim(x)
  res <- is.null(dim_x)
  if(!res && warn) {
    .warn_FALSE(x = x,
                text = paste0("has dimensions (", toString(dim_x),
                              ") instead of 'NULL'"))
  }

  res
}

.empty_OK <- function(x, allow_empty = allow_empty, warn = TRUE) {
  res <- allow_empty || all(nzchar(x, keepNA = FALSE))
  if(!res && warn) {
    .warn_FALSE(x = x,
                text = "contains empty characters while 'allow_empty' is 'FALSE'")
  }

  res
}

.is_type <- function(x, type, warn = TRUE) {
  stopifnot(length(type) == 1L, is.character(type), !is.na(type))

  if(type == "numeric") {
    res <- any(c("integer", "double") %in% typeof(x))
  } else {
    res <- type %in% typeof(x)
  }

  if(!res && warn) {
    .warn_FALSE(x = x,
                text = paste0("has type ", paste_quoted(typeof(x)),
                              " instead of ", paste_quoted(type)))
  }

  res
}

.length_OK <- function(x, allow_vector = FALSE, allow_zerolength = FALSE,
                       warn = TRUE) {
  length_x <- length(x)

  res_p1 <- allow_zerolength || length_x > 0L
  if(!res_p1 && warn) {
    .warn_FALSE(x = x,
                text = paste0("has length '", length_x,
                              "' while 'allow_zerolength' is 'FALSE'"))
  }
  if(!res_p1) {
    return(FALSE)
  }

  res_p2 <- allow_vector || length_x <= 1L
  if(!res_p2 && warn) {
    .warn_FALSE(x = x,
                text = paste0("has length '", length_x, "' instead of ",
                              if(allow_zerolength) {"'0' or "}, "'1'"))
  }
  res_p2
}

# To do
# - make more efficient if both 'allow_NA' and 'allow_NaN' are 'FALSE': then
#   using 'is.na()' without 'is.nan()' is faster?
.NAs_OK <- function(x, allow_NA = FALSE, allow_NaN = FALSE, warn = TRUE) {
  if(is.double(x)) {
    is_nan_x <- is.nan(x)
    res_p2 <- allow_NaN || !any(is_nan_x)
    if(!res_p2 && warn) {
      .warn_FALSE(x = x, text = "contains 'NaN' while 'allow_NaN' is 'FALSE'")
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
    .warn_FALSE(x = x, text = "contains 'NA' while 'allow_NA' is 'FALSE'")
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
#' The call that generated the invalid input, returned [invisibly][invisible()].
#'
#' @examples
#' .warn_FALSE(x = 1, text = "it is a number instead of a character")
#'
#' @noRd
.warn_FALSE <- function(x, text) {
  # To do:
  # - Adjust 'sys.calls()[1L]' to something like
  #   'deparse1(match.call(envir = parent.frame(sys.nframe() - 1L)))' to include
  #   the default arguments even if these were not entered (will need some
  #   effort to make 'match.call()' look in the correct environment).
  sys_call <- sys.calls()[1L] # alternative: deparse(sys.calls()[[1L]])

  # 'subst_arg' is 'allow_empty' for 'is_character(x = "a", allow_empty = 3)'
  subst_arg <- substitute(expr = x, env = sys.frame(sys.nframe() - 2L))
  warning("Call '", sys_call, "' with input of value ", paste_quoted(x),
          " to argument '", subst_arg, "' ", text, call. = FALSE)
  invisible(sys_call)
}
