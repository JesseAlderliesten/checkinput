#' Check that x is a Zero-Length Object
#'
#' Check that the length of `x` is zero, or, if `invert` is `TRUE`, that the
#' length of `x` is **not** zero.
#'
#' @inheritParams is_logical x warn
#' @inheritParams warn_invalid arg call
#' @param invert check that `x` is **not** a zero-length object?
#'
#' @returns
#' `TRUE` or `FALSE`
#'
#' @section Notes:
#' [Zero-length][length()] objects can have different [types][typeof()]: NULL
#' ([`NULL`]), logical (`logical(0)`), integer (`integer(0)`), double
#' (`numeric(0)`), complex (`complex(0)`), character (`character(0)`), and list
#' ([list()] and [data.frame()]).
#'
#' `""` is **not** a zero-length object: it has a `length` of one despite its
#' [width][nchar()] of zero characters. A [data frame][data.frame()] with zero
#' rows is **not** a zero-length object: it has `length` equal to the number of
#' columns. In contrast, a [matrix] with zero rows **is** a zero-length object,
#' see the `Examples`.
#'
#' [is.null()] should be used to check that an object is `NULL` and, more
#' generally, `isTRUE(all.equal(x, <zero-length object>))` should be used to
#' check equality to a zero-length object. Checking equality should **not** be
#' done by using [`==`][Comparison] because that leads to `logical(0)` if any of
#' the sides contains a zero-length object, which gives an error when used as
#' complete [conditional statement][Control].
#'
#' Although zero-length objects are discarded when combined into a vector with
#' other values, their types **are** taken into account for type coercion, see
#' the vignette *Type coercion*:
#' [`vignette("type_coercion", package = "checkinput")`](https://jessealderliesten.github.io/checkinput/articles/type_coercion.html).
#' For example, the numeric vector `314` will be coerced to the character vector
#' `"314"` when it is combined into a vector with zero-length `character(0)`,
#' such that `c(314, character(0))` results in the character vector `"314"`,
#' **not** in the numeric vector `314`.
#'
#' `all(logical(0))` returns `TRUE`, see the 'Note' in [all()]. This is also the
#' case for `all(numeric(0))` and `all(character(0))` that get coerced to type
#' `logical`.
#'
#' @family
#' collections of checks on type and length
#'
#' @seealso
#' Vignette *Type coercion*: `vignette("type_coercion", package = "checkinput")`.
#'
#' @examples
#' is_zerolength(x = character(0)) # TRUE
#' is_zerolength(x = NULL) # TRUE
#' is_zerolength(x = 0) # FALSE
#' is_zerolength(x = "") # FALSE
#'
#' is_zerolength(x = character(0), invert = TRUE) # FALSE
#' is_zerolength(x = NULL, invert = TRUE) # FALSE
#' is_zerolength(x = 0, invert = TRUE) # TRUE
#' is_zerolength(x = "", invert = TRUE) # TRUE
#'
#' df <- data.frame(a = 314)
#' zerorow_df <- df[numeric(0), , drop = FALSE]
#' # A matrix with zero rows *is* a zero-length object
#' is_zerolength(x = as.matrix(zerorow_df))
#' # A dataframe with zero rows is *not* a zero-length object
#' is_zerolength(x = zerorow_df)
#'
#' # Zero-length objects affect type coercion.
#' num <- 314
#' str(num) # num 314
#' zerochar <- character(0)
#' str(zerochar) # chr(0)
#' str(c(num, zerochar)) # chr "314", not num 314
#'
#' @export
is_zerolength <- function(x,
                          invert = FALSE,
                          warn = TRUE,
                          arg = "x",
                          call = match.call()) {
  stopifnot(is_logical(invert, arg = "invert", call = call),
            is_logical(warn, arg = "warn", call = call))

  length_x <- length(x)
  if(invert) {
    res <- length_x != 0L
  } else {
    res <- length_x == 0L
  }

  if(warn && !res) {
    warn_invalid(x = x,
                 arg = arg,
                 text = paste0("has length ", length_x, " instead of ",
                               if(invert) {"non-"}, "zero: ", paste_quoted(x)),
                 call = call)
  }
  res
}
