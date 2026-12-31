#' Check that x is Logical
#'
#' Check that `x` is a length-one [logical] vector with only allowed values.
#'
#' @param x object to check.
#' @param allow_zerolength `TRUE` or `FALSE`: allow
#' [zero-length][is_zerolength()] `x` of the correct [type][typeof()]?
#' @param allow_NA `TRUE` or `FALSE`: allow [`NA`] of the correct
#' [type][typeof()] in `x`?
#' @inheritParams warn_invalid arg call
#'
#' @details
#' `is_logical()` returns `TRUE` if `x` is
#'
#' - `TRUE`
#' - `FALSE`
#' - [`logical(0)`][is_zerolength()] and `allow_zerolength` is `TRUE`
#' - logical-type [`NA`] and `allow_NA` is `TRUE`
#'
#' Otherwise `FALSE` is returned, with warnings indicating the issues.
#'
#' @returns
#' `TRUE` or `FALSE`
#'
#' @family
#' collections of checks on type
#'
#' @examples
#' is_logical(TRUE) # TRUE
#' is_logical(c(TRUE, TRUE)) # FALSE: incorrect length
#' is_logical(2) # FALSE: type 'double' instead of 'logical'
#' is_logical(NA, allow_NA = FALSE) # FALSE: containing NAs
#' is_logical(NA, allow_NA = TRUE) # TRUE
#' is_logical(NA_character_, allow_NA = TRUE) # FALSE: type 'character' instead of 'logical'
#' is_logical(matrix(TRUE)) # FALSE: has non-NULL dimensions
#' is_logical(data.frame(TRUE)) # FALSE: dimensions (1, 1) instead of 'NULL'
#'
#' @export
is_logical <- function(x,
                       allow_zerolength = FALSE,
                       allow_NA = FALSE,
                       arg = "x",
                       call = match.call()) {
  stopifnot(isFALSE(allow_zerolength) || isTRUE(allow_zerolength),
            has_dim(allow_zerolength, dim = NULL, arg = "allow_zerolength",
                    call = call),
            isFALSE(allow_NA) || isTRUE(allow_NA),
            has_dim(allow_NA, dim = NULL, arg = "allow_NA", call = call))

  has_type(x, type = "logical", arg = arg, call = call) &&
    has_dim(x, dim = NULL, arg = arg, call = call) &&
    .length_OK(x,
               allow_vector = FALSE,
               allow_zerolength = allow_zerolength,
               arg = arg,
               call = call) &&
    .NAs_OK(x, allow_NA = allow_NA, arg = arg, call = call)
}
