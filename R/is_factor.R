#' Check that x is a Valid Factor
#'
#' Check that `x` is a valid [factor] with only allowed values in its [levels].
#'
#' @param allow_empty `TRUE` or `FALSE`: allow empty strings (`""`) in the
#' levels of `x`?
#' @param allow_zerolength `TRUE` or `FALSE`: allow
#' [zero-length][is_zerolength()] levels of `x`?
#' @param allow_NA `TRUE` or `FALSE`: allow [NA]s in the levels of `x`?
#' @param allow_NA_vals `TRUE` or `FALSE`: allow [NA]s in the values of `x`?
#' @param allow_NA_unrepaired `TRUE` or `FALSE`: allow [NA]s in the values of
#' `x` if they are **not** in the levels of `x`?
#' @param allow_unused `TRUE` or `FALSE`: allow unused levels in `x`?
#' @inheritParams warn_invalid arg call
#' @inheritParams is_logical x
#'
#' @details
#' `x` should be a [factor] with character-type [levels] according to
#' [all_characters()].
#'
#' [NA]s are allowed in the levels of `x` if `allow_NA` is `TRUE` and in the
#' values of `x` if `allow_NA_vals` is `TRUE`.
#'
#' If [NA]s are present in the levels of `x` but not in its values, a warning is
#' issued if `allow_NA` is `TRUE` but `allow_unused` is `FALSE`, warning about
#' `NA_character_` as level of `x` not being present as value:
#' `is_factor(addNA(factor("a")), allow_NA = TRUE, allow_unused = FALSE)`.
#'
#' If `NA`s are present in the values of `x` but not in its levels, a warning is
#' issued if `allow_NA_vals` is `TRUE` but `allow_NA_unrepaired` is `FALSE`,
#' warning about `NA_character_` as value in `x` not being present as level:
#' `is_factor(factor(x = c("a", "b"), levels = "a"), allow_NA_vals = TRUE, allow_NA_unrepaired = FALSE)`.
#'
#' Finally, `NA` can be present in both the levels of `x` and the values of `x`:
#' `addNA(factor(x = "a", levels = "b"))`. This is allowed if ...
#'
#' @returns
#' `TRUE` or `FALSE`
#'
#' @seealso
#' [addNA()], [factor()], [levels()] used by this function
#'
#' [progutils::reorder_levels()] and [progutils::replace_vals()] for operations
#' on factors
#'
#' @family
#' collections of checks on type and length
#'
#' @examples
#' char <- letters[c(1:2, 2:3)]
#' fact <- factor(char)
#' is_factor(fact) # TRUE
#' is_factor(char) # FALSE: an object of class 'character'
#'
#' fact_empty <- factor(c("a", "", "c"))
#' is_factor(fact_empty, allow_empty = TRUE) # TRUE
#' is_factor(fact_empty, allow_empty = FALSE) # FALSE: non-character levels
#'
#' f1 <- factor(1:2, levels = 1L) # NA in values
#' f2 <- addNA(f1)                # NA in values and levels
#' f3 <- addNA(factor(1L))        # NA in levels
#'
#' is_factor(f1)
#' is_factor(f2)
#' is_factor(f3)
#'
#' @export
is_factor <- function(x,
                      allow_empty = FALSE,
                      allow_zerolength = FALSE,
                      allow_NA = FALSE,
                      allow_NA_vals = FALSE,
                      allow_NA_unrepaired = TRUE,
                      allow_unused = TRUE,
                      arg = "x",
                      call = match.call()) {
  stopifnot(is_logical(allow_NA_vals, arg = "allow_NA_vals", call = call),
            is_logical(allow_NA_unrepaired,
                       arg = "allow_NA_unrepaired",
                       call = call),
            is_logical(allow_unused, arg = "allow_unused", call = call))

  if(!is.factor(x)) {
    if(!is.null(call)) {
      warn_invalid(x,
                   arg = arg,
                   text = paste0("is not a factor but an object of class ",
                                 paste_quoted(class(x))),
                   call = call)
    }
    return(FALSE)
  }

  levels_x <- levels(x)
  # To do:
  # - Issue a single warning instead of two?
  if(!all_characters(levels_x,
                     allow_empty = allow_empty,
                     allow_zerolength = allow_zerolength,
                     allow_NA = allow_NA,
                     arg = arg,
                     call = call)) {
    if(!is.null(call)) {
      bool_problem <- !vapply(
        X = levels_x,
        FUN = all_characters,
        FUN.VALUE = logical(1),
        allow_empty = allow_empty,
        allow_zerolength = allow_zerolength,
        allow_NA = allow_NA,
        call = NULL)
      warn_invalid(x,
                   arg = arg,
                   text = paste0("has non-character levels according to",
                                 " 'checkinput::all_characters(x, ...)': ",
                                 paste_quoted(levels_x[bool_problem])),
                   call = call)
    }
    return(FALSE)
  }

  # Need 'as.character()' to work if 'NA' is present as level
  # in 'x', i.e., if 'x <- addNA(x)' has been called.
  if(!allow_NA_vals && anyNA(as.character(x))) {
    if(!is.null(call)) {
      warn_invalid(x,
                   arg = arg,
                   text = "contains 'NA' while 'allow_NA_vals' is 'FALSE'",
                   call = call)
    }
    return(FALSE)
  }

  if(!allow_NA_unrepaired && !anyNA(levels(x)) && anyNA(as.character(x))) {
    if(!is.null(call)) {
      warn_invalid(x,
                   arg = arg,
                   text = paste0("contains 'NA' as value but not as level",
                                 " while 'allow_NA_unrepaired' is 'FALSE'"),
                   call = call)
    }
    return(FALSE)
  }

  if(!allow_unused) {
    levels_unused <- levels_x[!(levels_x %in% levels(droplevels(x)))]
    if(length(levels_unused) > 0L) {
      if(!is.null(call)) {
        warn_invalid(x,
                     arg = arg,
                     text = paste0("contains levels that are not present as",
                                   " values while 'allow_unused' is 'FALSE':\n",
                                   paste_quoted(levels_unused)),
                     call = call)
      }
      return(FALSE)
    }
  }

  TRUE
}
