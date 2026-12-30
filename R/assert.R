.all_nonnegative <- function(x, warn = TRUE, arg = "x", call = match.call()) {
  res <- all(x >= 0, na.rm = TRUE)
  if(!res && warn) {
    warn_invalid(x = x, arg = arg, text = "contains negative numbers", call = call)
  }

  res
}

.all_positive <- function(x, warn = TRUE, arg = "x", call = match.call()) {
  res <- all(x > 0, na.rm = TRUE)
  if(!res && warn) {
    warn_invalid(x = x, arg = arg, text = "contains non-positive numbers", call = call)
  }

  res
}

# Useful to return `FALSE` for matrices with a single logical value
.dim_NULL <- function(x, warn = TRUE, arg = "x", call = match.call()) {
  dim_x <- dim(x)
  res <- is.null(dim_x)
  if(!res && warn) {
    warn_invalid(x = x,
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
    warn_invalid(x = x,
                 arg = arg,
                 text = paste0("contains empty characters while",
                               " 'allow_empty' is 'FALSE'"),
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
    warn_invalid(x = x,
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
    warn_invalid(x = x,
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
      warn_invalid(x = x,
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
    warn_invalid(x = x,
                 arg = arg,
                 text = "contains 'NA' while 'allow_NA' is 'FALSE'",
                 call = call)
  }

  res_p1 && res_p2
}
