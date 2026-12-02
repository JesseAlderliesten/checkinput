#' Quote and Concatenate to a String
#'
#' Quote elements of a vector and concatenate the result to a single character
#' string.
#'
#' @param x Dimensionless object to be converted to a single character string.
#' @param collapse Non-empty [character string][is_character()] used to separate
#' the quoted elements of `x`.
#'
#' @details
#' Some values are handled specially to print clearer:
#'
#' - `NULL` is returned as `"'NULL'"`
#' - non-`NULL` zero-length objects are returned as `"'<type>(0)'"`, e.g.,
#'   `"'character(0)'"`; for `numeric(0)` this is `"'double(0)'"`
#' - `""` is returned as `'""'`
#' - logical `NA` is returned as `"'NA'"`
#' - non-logical `NA` is returned as `"'NA_<type>_'"` (e.g., `"'NA_integer_'"`;
#'   for `NA_real_` this is `"'NA_double_'"` and for `NA`s in [factors][factor]
#'   this is `"'NA_character_'"`).
#'
#' @returns
#' A character string consisting of the elements of `x` surrounded by single
#' quotes, separated by the string given in `collapse`. See 'Details' on the
#' handling of some special values in `x`.
#'
#' @section Notes:
#' An error is thrown if multiple arguments are provided because then `x`
#' probably was accidentally not [combined][c()]. For example, the call
#' `paste_quoted("a", "b")` will return the error `unused argument ("b")`. The
#' probably intended call is `paste_quoted(c("a", "b"))`, returning `"'a', 'b'"`.
#'
#' [names][names()] of `x` are dropped by `paste_quoted()`, with a
#' [warning][warning()]. Use [unname()] on named `x` to prevent such warnings
#' and use `progutils::vect_to_char(x)` for numeric `x` to preserve names.
#'
#' @seealso
#' [toString()] which is shorthand for `paste(x, collapse = ", ")`;
#' [`Quotes`] and [sQuote()] for documentation on quotes;
#' [paste0()];
#' `progutils::unpaste_unquote()` for the approximate opposite of
#' `paste_quoted()`;
#' `progutils::vect_to_char()` to preserve names and round values of numeric `x`
#'
#' @family functions to modify character vectors
#'
#' @examples
#' paste_quoted(c(3, 4)) # "'3', '4'"
#'
#' # Handling of special values
#' paste_quoted(NULL) # "'NULL'"
#' paste_quoted(NA_character_) # "'NA_character_'"
#' paste_quoted(NA_real_) # "'NA_double_'"
#' paste_quoted(numeric(0)) # "'double(0)'"
#'
#' # Warns about dropping names:
#' paste_quoted(c(a = 3, b = 4)) # "'3', '4'"
#'
#' # separate '3' and '4' by a newline:
#' paste_quoted(c(3, 4), collapse = "\n")
#'
#' @export
paste_quoted <- function(x, collapse = ", ") {
  stopifnot(!is.list(x), is.null(dim(x)), is_character(collapse))

  if(!is.null(names(x))) {
    warning_text <- "'x' has names, these will be discarded."
    if(is.numeric(x)) {
      warning_text <- paste0(warning_text,
                             "\nUse progutils::vect_to_char() instead of",
                             " paste_quoted() to preserve names of numeric 'x'.")
    }
    warning(warning_text)
  }

  if(is.factor(x)) {
    x <- as.character(x)
  }

  if(length(x) == 0L) {
    if(is.null(x)) {
      x <- "NULL"
    } else {
      x <- paste0(typeof(x), "(0)")
    }
  }

  bool_NA <- is.na(x) & !is.nan(x)
  if(any(bool_NA)) {
    if(!is.logical(x)) {
      x[bool_NA] <- paste0("NA_", typeof(x), "_")
    }
  }

  bool_zchar <- !nzchar(x)
  if(any(bool_zchar)) {
    x[bool_zchar] <- "\"\""
  }

  # Same as paste0(sQuote(x, q = FALSE), collapse = collapse) but much faster
  paste0("'", paste(x, collapse = paste0("'", collapse, "'")), "'")
}
