#' Quote and Concatenate to a String
#'
#' Quote elements of a vector and concatenate the result to a single character
#' string.
#'
#' @param x Object to be converted to a single character string.
#' @param collapse Non-empty [character string][is_character()] used to separate
#' the quoted elements of `x`.
#'
#' @details
#' [Lists][is.list()], objects with non-[NULL] [dimensions][dim()], and
#' non-[vector][is.vector()] objects are converted to a character vector through
#' [`as.vector(x = x, mode = "character")`][as.vector()], with a warning unless
#' `x` is a [factor] and the coercion occurs silently.
#'
#' Some values are handled specially to print clearer:
#'
#' - `NULL` is returned as `"'NULL'"`
#' - non-`NULL` zero-length objects are returned as `"'<type>(0)'"`, e.g.,
#'   `"'character(0)'"`; for `numeric(0)` this is `"'double(0)'"` and for
#'   `"factor()"` this is `integer(0)`
#' - logical `NA` is returned as `"'NA'"`
#' - non-logical `NA` is returned as `"'NA_<type>_'"` (e.g., `"'NA_integer_'"`;
#'   for `NA_real_` this is `"'NA_double_'"` and for `NA`s in [factors][factor]
#'   this is `"'NA_character_'"`)
#' - `""` is returned as `'""'`
#'
#' @returns
#' A character string consisting of the elements of `x` surrounded by single
#' quotes, separated by the string given in `collapse`. See 'Details' on the
#' handling of some special values in `x`.
#'
#' @section Notes:
#' [names][names()] and [dimnames][dimnames()] of `x` are dropped, with a
#' [warning][warning()] suggesting to use
#' [`progutils::vect_to_char(x)`](
#' https://jessealderliesten.github.io/progutils/reference/vect_to_char.html)
#' to preserve names. Use [unname()] on named `x` to prevent such warnings.
#'
#' @seealso
#' [`Quotes`] and [sQuote()] for documentation on quotes;
#' [toString()] which is shorthand for `paste(x, collapse = ", ")`;
#' [paste0()];
#' [`progutils::unpaste_unquote()`](
#' https://jessealderliesten.github.io/progutils/reference/unpaste_unquote)
#' for the approximate opposite of
#' `paste_quoted()`;
#' [`progutils::vect_to_char(x)`](
#' https://jessealderliesten.github.io/progutils/reference/vect_to_char.html)
#' to preserve names and round values of numeric `x`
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
#' paste_quoted(c(3, 4), collapse = "\n") # "'3'\n'4'"
#'
#' # data frames and matrices in 'x' lead to warnings about discarding
#' # dimnames and using as.vector(x, mode = "character")
#' x_df <- data.frame(a = c(3.14, 6.28), b = 1:2)
#' paste_quoted(x_df) # "'c(3.14, 6.28)', '1:2'"
#' paste_quoted(as.matrix(x_df)) # "'3.14', '6.28', '1', '2'"
#'
#' @export
paste_quoted <- function(x, collapse = ", ") {
  stopifnot(is_character(collapse))

  if(!is.null(names(x)) && is.null(dimnames(x))) {
    warning("'x' has names, these will be discarded. Use",
            " progutils::vect_to_char(x)\ninstead of",
            " paste_quoted(x) to preserve names of 'x'.")
  }

  if(length(x) == 0L) {
    if(is.null(x)) {
      x <- "NULL"
    } else {
      x <- paste0(typeof(x), "(0)")
    }
  }

  if(is.list(x) || !is.null(dim(x)) || !is.vector(x = x)) {
    if(!is.null(dimnames(x))) {
      warning("'x' has dimnames, these will be discarded.")
    }
    if(!is.factor(x)) {
      warning("Used as.vector(x, mode = \"character\") to convert 'x' of type ",
              typeof(x), " to a vector")
    }
    x <- as.vector(x = x, mode = "character")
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
