#' Explain Why Input is Invalid
#'
#' @param x the invalid input.
#' @param arg the name of the argument the invalid input was supplied to.
#' @param text a [character string][checkinput::is_character()] describing why
#' the input is invalid, or `character(0)`.
#' @param call the call that generated the invalid input. This is intended to be
#' the call that was entered by the user instead of the final call in which
#' invalid input was encountered. **No** warning is issued when invalid input is
#' encountered but `call` is [NULL].
#'
#' @details
#' A [warning] is issued indicating the invalid input, the argument to which it
#' was supplied, and the call the user entered that ultimately led to the
#' invalid input. If `text` is not `character(0)`, it is included to describe
#' why the input is invalid.
#'
#' @returns
#' A list containing the input, returned [invisibly][invisible()].
#'
#' @family
#' collections of utility functions
#'
#' @examples
#' h <- 3
#' is_character(allow_N = TRUE, x = h) # FALSE
#' all_characters(allow_N = TRUE, x = h) # FALSE
#'
#' k <- "a"
#' try(is_character(allow_N = NA, x = k)) # Error
#' try(all_characters(allow_N = NA, x = k)) # Error
#'
#' m <- NA
#' try(is_character(allow_zerolength = TRUE, allow_empty = h, x = m)) # Error
#'
#' @export
warn_invalid <- function(x,
                         arg = "x",
                         text = character(0),
                         call = match.call()) {
  stopifnot(is.character(text), length(text) < 2L)
  res <- list(x = x, arg = arg, text = text, call = call)
  if(is.null(call)) {
    return(invisible(res))
  }

  warning("Input ", paste_quoted(deparse1(x)), " to argument ",
          paste_quoted(arg), " ", text,
          ".\nThis invalid input occurred in the call ",
          paste_quoted(deparse1(call)), call. = FALSE)

  # An early return occurs if 'call' is 'NULL'
  invisible(res)
}
