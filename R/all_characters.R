#' Check that x is Character
#'
#' Check that `x` is a [character vector][is.character()] of the correct length
#' with only allowed values.
#'
#' @inheritParams is_logical x allow_zerolength allow_NA warn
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
#' is_character(c("a", "b")) # FALSE: incorrect length
#' all_characters(c("a", "b")) # TRUE
#' is_character(2) # FALSE: incorrect type
#' is_character(NA_character_, allow_NA = FALSE) # FALSE
#' is_character(NA_character_, allow_NA = TRUE) # TRUE
#' is_character(NA, allow_NA = TRUE) # FALSE: incorrect type
#' is_character(factor("a")) # FALSE: incorrect type
#' all_characters(matrix("a")) # FALSE: has non-NULL dimensions
#' all_characters(data.frame("a")) # FALSE: has non-NULL dimensions
#'
#' @export
all_characters <- function(x,
                           allow_empty = FALSE,
                           allow_zerolength = FALSE,
                           allow_NA = FALSE,
                           warn = TRUE) {
  stopifnot(is_logical(allow_empty),
            is_logical(allow_zerolength),
            is_logical(allow_NA),
            is_logical(warn))

  .is_type(x = x, type = "character", warn = warn) &&
    .dim_NULL(x = x, warn = warn) &&
    .length_OK(x,
               allow_vector = TRUE,
               allow_zerolength = allow_zerolength,
               warn = warn) &&
    .NAs_OK(x = x, allow_NA = allow_NA, warn = warn) &&
    .empty_OK(x = x, allow_empty = allow_empty, warn = warn)
}

#' @rdname all_characters
#' @export
is_character <- function(x,
                         allow_empty = FALSE,
                         allow_zerolength = FALSE,
                         allow_NA = FALSE,
                         warn = TRUE) {
  # Argument checking is deferred to all_characters()
  all_characters(x,
                 allow_empty = allow_empty,
                 allow_zerolength = allow_zerolength,
                 allow_NA = allow_NA,
                 warn = warn) &&
    .length_OK(x,
               allow_vector = FALSE,
               allow_zerolength = allow_zerolength,
               warn = warn)
}
