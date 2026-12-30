#' Check that x is Character
#'
#' Check that `x` is a [character vector][is.character()] of the correct length
#' with only allowed values.
#'
#' @inheritParams is_logical x allow_zerolength allow_NA warn
#' @inheritParams warn_invalid arg call
#' @param allow_empty `TRUE` or `FALSE`: allow empty strings (`""`) in `x`?
#'
#' @details
#' `is_character()` and `all_characters()` return `TRUE` for empty strings
#' (`""`) if `allow_empty` is `TRUE`, and for [`NA_character_`] if `allow_NA` is
#' `TRUE`. They return `FALSE` for [factor]s, see the last `Example`.
#'
#' `is_character()` returns `TRUE` for `x` with length one and `all_characters()`
#' returns `TRUE` for `x` with length larger than zero. Both functions return
#' `TRUE` for character-type zero-length `x` if `allow_zerolength` is `TRUE`.
#'
#' @returns
#' `TRUE` or `FALSE`
#'
#' @family
#' collections of checks on type and length
#'
#' @examples
#' is_character("a") # TRUE
#' is_character(c("a", "b")) # FALSE: length '2' instead of '1'
#' all_characters(c("a", "b")) # TRUE
#' is_character(2) # FALSE: type 'double' instead of 'character'
#' is_character(NA_character_, allow_NA = FALSE) # FALSE: 'NA' while 'allow_NA' is 'FALSE'
#' is_character(NA_character_, allow_NA = TRUE) # TRUE
#' is_character(NA, allow_NA = TRUE) # FALSE: type 'logical' instead of 'character'
#' is_character(factor("a")) # FALSE: type 'integer' instead of 'character'
#' all_characters(data.frame("a")) # FALSE: type 'list' instead of 'character'
#' all_characters(matrix("a")) # FALSE: dimensions (1, 1) instead of 'NULL'
#'
#' @export
all_characters <- function(x,
                           allow_empty = FALSE,
                           allow_zerolength = FALSE,
                           allow_NA = FALSE,
                           warn = TRUE,
                           arg = "x",
                           call = match.call()) {

  stopifnot(is_logical(allow_empty, arg = "allow_empty", call = call),
            is_logical(allow_zerolength, arg = "allow_zerolength", call = call),
            is_logical(allow_NA, arg = "allow_NA", call = call),
            is_logical(warn, arg = "warn", call = call))

  has_type(x, type = "character", warn = warn, call = call) &&
    .dim_NULL(x, warn = warn, call = call) &&
    .length_OK(x,
               allow_vector = TRUE,
               allow_zerolength = allow_zerolength,
               warn = warn,
               arg = arg,
               call = call) &&
    .NAs_OK(x, allow_NA = allow_NA, warn = warn, arg = arg, call = call) &&
    .empty_OK(x, allow_empty = allow_empty, warn = warn, arg = arg, call = call)
}

#' @rdname all_characters
#' @export
is_character <- function(x,
                         allow_empty = FALSE,
                         allow_zerolength = FALSE,
                         allow_NA = FALSE,
                         warn = TRUE,
                         arg = "x",
                         call = match.call()) {
  # Argument checking is deferred to all_characters()
  all_characters(x,
                 allow_empty = allow_empty,
                 allow_zerolength = allow_zerolength,
                 allow_NA = allow_NA,
                 warn = warn,
                 arg = arg,
                 call = call) &&
    .length_OK(x,
               allow_vector = FALSE,
               allow_zerolength = allow_zerolength,
               warn = warn,
               arg = arg,
               call = call)
}
