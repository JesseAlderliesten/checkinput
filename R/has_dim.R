#' Check that x Has the Correct Dimensions
#'
#' @param dim a [numeric vector][all_numbers()] containing at least two elements
#' indicating the desired [dimensions][dim()] of `x`, or [NULL] to check that
#' `x` does **not** have dimensions, i.e., that `x` is a vector.
#' @inheritParams is_logical x
#' @inheritParams warn_invalid arg call
#'
#' @returns
#' `TRUE` or `FALSE`
#'
#' @family collections of checks on length and dimensions
#'
#' @examples
#' has_dim(1:6, dim = NULL) # TRUE
#' has_dim(1:6, dim = c(1, 6)) # FALSE: 'NULL' instead of 'c(1, 6)'
#' has_dim(matrix(1:6, nrow = 2), dim = c(2, 3)) # TRUE
#' has_dim(matrix(1:6, nrow = 2), dim = c(3, 2)) # FALSE: '2:3' instead of 'c(3, 2)'
#' has_dim(matrix(1:6, nrow = 2)) # FALSE: '2:3' instead of 'NULL'
#'
#' @export
has_dim <- function(x, dim = NULL, arg = "x", call = match.call()) {
  if(!is.null(dim)) {
    stopifnot(has_type(x = dim, type = "numeric", arg = "dim", call = call),
              length(dim) >= 2L, !is.na(dim))
  }
  dim_x <- dim(x)

  res <- isTRUE(all.equal(dim, dim_x))
  if(!res) {
    warn_invalid(x = x,
                 arg = arg,
                 text = paste0("has dimensions ", paste_quoted(deparse1(dim_x)),
                               " instead of ", paste_quoted(deparse1(dim))),
                 call = call)
  }

  res
}
