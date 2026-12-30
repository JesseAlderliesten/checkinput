#' Check that x Contains Numbers
#'
#' Check that `x` is a [numeric] vector of the correct length with numbers of
#' the correct [sign].
#'
#' @inheritParams is_logical x allow_zerolength allow_NA warn
#' @inheritParams warn_invalid arg call
#' @param allow_NaN `TRUE` or `FALSE`: allow [`NaN`] in `x`?
#'
#' @details
#' `is_number()`, `all_numbers()`, `all_nonnegative()` and `is_nonnegative()`
#' return `TRUE` for zero, whereas `is_positive()` returns `FALSE` for zero.
#'
#' `is_number()`, `is_nonnegative()`, and `is_positive()` return `TRUE` for `x`
#' with length one. `all_numbers()` and `all_nonnegative()` return `TRUE` for
#' `x` with length larger than zero.
#'
#' All these functions return `TRUE`:
#'
#' - for numeric-type [zero-length][is_zerolength()] `x` if `allow_zerolength`
#'   is `TRUE`.
#' - for `-Inf` and [`Inf`] if it has the correct sign
#' - for [`NA_integer_`] and `NA_real_` if `allow_NA` is `TRUE`. Even then these
#'   functions return `FALSE` for `NA_complex_` because that is [`complex`]
#'   instead of [`numeric`].
#' - for [`NaN`] (which is `numeric`, despite meaning 'not a number') if
#'   `allow_NaN` is `TRUE`.
#'
#' @returns
#' `TRUE` or `FALSE`
#'
#' @section Programming Notes:
#' [is.numeric()] returns `TRUE` if its input is of [type] [`double`] or
#' [`integer`], i.e., a floating-point number such as `3.2` or an integer such
#' as `3L`, respectively, and is **not** a factor. In contrast,
#' `class(x) == "numeric"` (or, more robust, `inherits(x = x, what = "numeric")`)
#' returns `TRUE` if the [class] of `x` is `numeric`, which is the case for
#' floating-point numbers but not for integers that have class `integer`, see
#' the 'Note on names' in `help("is.numeric")` and section
#' ['class, type, and mode'](
#' https://jessealderliesten.github.io/checkinput/articles/type_coercion.html#class-type-and-mode)
#' in vignette *type_coercion*:
#' `vignette("type_coercion", package = "checkinput")`.
#'
#' @family
#' collections of checks on type and length
#'
#' @examples
#' is_number(x = 1) # TRUE
#' is_number(x = 3.14) # TRUE
#' is_number(x = Inf) # TRUE
#' is_number(x = c(1, 2)) # FALSE: length '2' instead of '1'
#' all_numbers(x = c(1, 2)) # TRUE
#' is_number(x = "a") # FALSE: type 'character' instead of 'numeric'
#'
#' is_number(x = numeric(0), allow_zerolength = FALSE) # FALSE: length '0'
#' is_number(x = numeric(0), allow_zerolength = TRUE) # TRUE
#'
#' is_number(x = NA_real_, allow_NA = FALSE) # FALSE
#' is_number(x = NA_real_, allow_NA = TRUE) # TRUE
#' # FALSE: type 'character' instead of 'numeric':
#' is_number(x = NA_character_, allow_NA = TRUE)
#' # FALSE, need allow_NaN = TRUE to allow NaN:
#' is_number(x = NaN, allow_NA = TRUE)
#' is_number(x = NaN, allow_NaN = TRUE) # TRUE
#'
#' all_numbers(matrix(2)) # FALSE: dimensions (1, 1) instead of 'NULL'
#' all_numbers(data.frame(2)) # FALSE: type 'list' instead of 'numeric'
#'
#' is_nonnegative(x = 3) # TRUE
#' is_nonnegative(x = 0) # TRUE
#' all_nonnegative(x = c(3, 0)) # TRUE
#' all_nonnegative(x = numeric(0), allow_zerolength = TRUE) # TRUE
#'
#' is_positive(x = 3) # TRUE
#' is_positive(x = 0) # FALSE: contains non-positive numbers
#'
#' @export
is_number <- function(x,
                      allow_zerolength = FALSE,
                      allow_NA = FALSE,
                      allow_NaN = FALSE,
                      warn = TRUE,
                      arg = "x",
                      call = match.call()) {
  stopifnot(is_logical(allow_zerolength, arg = "allow_zerolength", call = call),
            is_logical(allow_NA, arg = "allow_NA", call = call),
            is_logical(allow_NaN, arg = "allow_NaN", call = call),
            is_logical(warn, arg = "warn", call = call))

  has_type(x, type = "numeric", warn = warn, call = call) &&
    .dim_NULL(x, warn = warn, call = call) &&
    .length_OK(x,
               allow_vector = FALSE,
               allow_zerolength = allow_zerolength,
               warn = warn,
               arg = arg,
               call = call) &&
    .NAs_OK(x,
            allow_NA = allow_NA,
            allow_NaN = allow_NaN,
            warn = warn,
            arg = arg,
            call = call)
}

#' @rdname is_number
#' @export
all_numbers <- function(x,
                        allow_zerolength = FALSE,
                        allow_NA = FALSE,
                        allow_NaN = FALSE,
                        warn = TRUE,
                        arg = "x",
                        call = match.call()) {
  stopifnot(is_logical(allow_zerolength, arg = "allow_zerolength", call = call),
            is_logical(allow_NA, arg = "allow_NA", call = call),
            is_logical(allow_NaN, arg = "allow_NaN", call = call),
            is_logical(warn, arg = "warn", call = call))

  has_type(x, type = "numeric", warn = warn, call = call) &&
    .dim_NULL(x, warn = warn, call = call) &&
    .length_OK(x,
               allow_vector = TRUE,
               allow_zerolength = allow_zerolength,
               warn = warn,
               arg = arg,
               call = call) &&
    .NAs_OK(x,
            allow_NA = allow_NA,
            allow_NaN = allow_NaN,
            warn = warn,
            arg = arg,
            call = call)
}

#' @rdname is_number
#' @export
is_nonnegative <- function(x,
                           allow_zerolength = FALSE,
                           allow_NA = FALSE,
                           allow_NaN = FALSE,
                           warn = TRUE,
                           arg = "x",
                           call = match.call()) {
  is_number(x,
            allow_zerolength = allow_zerolength,
            allow_NA = allow_NA,
            allow_NaN = allow_NaN,
            warn = warn,
            arg = arg,
            call = call) &&
    .all_nonnegative(x, warn = warn, call = call)
}

#' @rdname is_number
#' @export
all_nonnegative <- function(x,
                            allow_zerolength = FALSE,
                            allow_NA = FALSE,
                            allow_NaN = FALSE,
                            warn = TRUE,
                            arg = "x",
                            call = match.call()) {
  all_numbers(x,
              allow_zerolength = allow_zerolength,
              allow_NA = allow_NA,
              allow_NaN = allow_NaN,
              warn = warn,
              arg = arg,
              call = call) &&
    .all_nonnegative(x, warn = warn, call = call)
}

#' @rdname is_number
#' @export
is_positive <- function(x,
                        allow_zerolength = FALSE,
                        allow_NA = FALSE,
                        allow_NaN = FALSE,
                        arg = "x",
                        warn = TRUE,
                        call = match.call()) {

  is_number(x,
            allow_zerolength = allow_zerolength,
            allow_NA = allow_NA,
            allow_NaN = allow_NaN,
            warn = warn,
            arg = arg,
            call = call) &&
    .all_positive(x, warn = warn, call = call)
}
