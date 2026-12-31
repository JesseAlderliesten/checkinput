#' Quote and Concatenate to a String
#'
#' Quote elements of a vector and concatenate the result to a character string.
#'
#' @param x Object to be converted to a character string.
#'
#' @details
#' Empty quotes (`""`) and zero-length objects are modified to show which kind
#' of object is involved instead of showing empty line.
#'
#' [`NA`]s other than [`NaN`] are modified to show which kind of `NA` is
#' involved instead of showing `NA` for any type of `NA`, except when `NA`s
#' occur in [factors][factor()] which **are** shown as `NA`.
#'
#' The handling of factors **might change** in future releases.
#'
#' @returns
#' A character string consisting of the elements of `x` surrounded by single
#' quotes, separated by commas.
#'
#' @seealso
#' [`progutils::paste_quoted()`](
#' https://jessealderliesten.github.io/progutils/reference/paste_quoted.html)
#' for a fuller version of this function.
#'
#' @family
#' collections of utility functions
#'
#' @examples
#' paste_quoted(c(3, 4)) # "'3', '4'"
#'
#' # Nicer handling of special values
#' message(paste_quoted(NULL))       # 'NULL'
#' message(NULL)                     # <empty>
#' message(paste_quoted(logical(0))) # 'logical(0)'
#' message(logical(0))               # <empty>
#' message(paste_quoted(""))         # '""'
#' message("")                       # <empty>
#' message(paste_quoted(NA))         # 'NA'
#' message(NA)                       # 'NA'
#' message(paste_quoted(NA_real_))   # 'NA_real_'
#' message(NA_real_)                 # 'NA'
#'
#' # NAs in factors are all shown as 'NA', irrespective of their type
#' message(paste_quoted(as.factor(c("a", NA_character_, "a"))))
#' # 'a', 'NA', 'a'
#' message(paste_quoted(as.factor(c(1, NA_real_, 1))))
#' # '1', 'NA', '1'
#' message(paste_quoted(as.factor(c(TRUE, NA))))
#' # 'TRUE', 'NA'
#'
#' # Zero-length input to factors shows the complete structure:
#' message(paste_quoted(as.factor(logical(0))))
#' # 'structure(integer(0), levels = character(0), class = "factor")'
#' # which is verbose but correct, see dput(as.factor(logical(0))):
#'
#' @export
paste_quoted <- function(x) {
  length_x <- length(x)

  if(is.list(x) && length_x > 0L) {
    x <- unlist(x)
  }

  # Using 'is_zerolength(x)' would lead to errors caused by infinite recursion
  if(length_x == 0L) {
    x <- deparse(x)
  }

  if(is.factor(x)) {
    # Prevent warning 'In `[<-.factor`(`*tmp*`, bool_NA, value = "NA_integer_"):
    # invalid factor level, NA generated' in the assignment 'x[bool_NA] <- ...'
    # later on for factors with 'NA' in its values but not in its levels, e.g.,
    # when 'x <- addNA(x)' was not called.
    x <- addNA(x)
  }

  if(is.double(x)) {
    bool_NA <- is.na(x) & !is.nan(x)
  } else {
    # 'is.language(x)' is 'TRUE' for 'x' of types 'language' and 'symbol'
    # (= type 'name'), created from 'deparse(x)', for which 'is.na(x)' throws
    # warnings like 'is.na() applied to non-(list or vector) of type 'language''
    if(is.language(x)) {
      bool_NA <- FALSE
    } else {
      bool_NA <- is.na(x)
    }
  }

  if(any(bool_NA)) {
    x[bool_NA] <- switch(
      typeof(x),
      "logical" = "NA",
      "double" = "NA_real_",
      paste0("NA_", typeof(x), "_")
    )
  }

  if(is.character(x)) {
    bool_zchar <- !nzchar(x)
    if(any(bool_zchar)) {
      x[bool_zchar] <- "\"\""
    }
  }

  # Same as paste0(sQuote(x, q = FALSE), collapse = ", ") but much faster
  paste0("'", paste0(x, collapse = "', '"), "'")
}
