#' Check that x Contains Unique, Syntactically Valid, Unadjusted Names
#'
#' Check that `x` is a character vector with unique, syntactically valid names
#' that do not suggest they were adjusted or automatically created.
#'
#' @inheritParams is_logical x
#'
#' @details
#' ## Character
#' `x` should be a [character vector][is.character()]: otherwise the names are
#' not syntactically valid.
#'
#' ## Unique names
#' The names in `x` should be unique (see [make.unique()]): \R functions are not
#' guaranteed to handle non-unique names correctly. For example, not all
#' operations on [data frames][data.frame()] will preserve duplicated column
#' names.
#'
#' ## Syntactically valid names
#' The names in `x` should be [syntactically valid][make.names()]: operations
#' involving syntactically invalid names might, by definition, give undocumented
#' results.
#'
#' Syntactically valid names only consist of letters, numbers, dots and
#' underscores; start with a letter, or with a dot not followed by a number; and
#' are **not** [reserved] words such as [`for`], [`NA`], only dots, or two dots
#' followed by a number (the latter two are **not** adjusted by [make.names()]).
#' The definition of **letter** depends on the used [locale][locales], such that
#' accented letters like `é` and letters like the German Eszett, that is only
#' present in some alphabets, are allowed by `all_names()` if they are encoded
#' in the used locale. See the 'Programming Notes' on a stricter check
#' that would **not** allow these characters to make a locale-independent check.
#'
#' ## Unsuspicious names
#' Names in `x` should not be suspicious: suspicious names might have arisen
#' from names have silently been adjusted, for example when data was read into
#' \R.
#'
#' A suspicious name is a syntactically valid name that contains a pattern
#' suggesting it originally was not unique or not syntactically valid and has
#' been **adjusted** into a [unique][make.unique()] syntactically valid name.
#'
#' `all_names()` **tries** to recognise suspicious names that have been adjusted
#' by [make.names()], which is used by [data.frame()], [utils::read.csv()], and
#' `data.table::fread(x, header = TRUE, check.names = TRUE)`; and suspicious
#' names that have been adjusted by made by
#' `vctrs::vec_as_names(x, repair = "universal")` which is used throughout the
#' [tidyverse](https://tidyverse.org/). Recognition of suspicious names is
#' partly based on the assumption that names originally did not contain any
#' dots, see the first item in the list below.
#'
#' - adjustments to replace invalid characters (i.e., characters that are not a
#'   letter, number, dot or underscore):
#'   - `make.names()` and `vctrs::vec_as_names(x, repair = "universal")` replace
#'     such characters with a dot. Their identification by `all_names()` is
#'     based on the assumption that names originally did **not** contain any
#'     dots, which is good practice preventing names containing a dot from being
#'     confused with [methods][UseMethod] used on [classed objects][is.object],
#'     even though that practice is not strictly followed in base \R, e.g., as
#'     shown by the function name [data.frame()].
#' - adjustments to make duplicated names unique:
#'   - `make.names(x, unique = TRUE)` appends a dot followed by a number but
#'     does **not** adjust the first member of a duplicate:\cr
#'     `make.names(c("a", "b", "c", "b", "a"), unique = TRUE)` returns\cr
#'     `c("a", "b", "c", "b.1", "a.1")`
#'   - `vctrs::vec_as_names(x, repair = "universal")` appends three dots
#'     followed by a number and **does** adjust the first member of a duplicate:\cr
#'     `vctrs::vec_as_names(c("a", "b", "c", "b", "a"), repair = "universal")`
#'     returns\cr`c("a...1", "b...2", "c", "b...4", "a...5")`, with the added
#'     number indicating the position in the vector
#' - adjustments to make [reserved] words valid:
#'   - `make.names()` appends a dot
#'   - `vctrs::vec_as_names(x, repair = "universal")` prepends a dot
#' - adjustments to make names that did not start with a letter, nor with a dot
#'   not followed by a number, syntactically valid:
#'   - `make.names()` prepends `X`
#'   - `vctrs::vec_as_names(x, repair = "universal")` prepends one or more dots
#' - adjustments to name unnamed columns:
#'   - `as.data.frame()` and `read.csv(..., header = FALSE)` use pattern `V1`,
#'     `V2`, `V3`
#'   - `read.csv(..., header = TRUE)` uses pattern `X`, `X.1`, `X.2`
#'   - `data.frame()` creates names in a complex way, see the section 'Value' in
#'     [data.frame()] for some details. `all_names()` only detects names created
#'     for unnamed columns if the names were syntactically invalid and therefore
#'     got `X` put in front of them.
#'
#'   It is **not** required that a complete sequence of suspicious names is
#'   present, e.g., `V3` will be flagged as suspicious even if `V1` and `V2` are
#'   absent.
#'
#' @returns
#' `TRUE` or `FALSE`, indicating if `x` is a character vector that consists of
#' unique, syntactically valid names that do **not** suggest they were adjusted
#' or automatically created.
#'
#' @section Programming Notes:
#'
#' ## Regular expressions
#' The [regular expressions][base::regex] used to identify suspicious names are
#' created using the following elements:
#' - `^` and `$` to require a pattern to start at the beginning of a string or
#'   reach the end of a string, respectively
#' - `*` or `+` to indicate the preceding symbol should be present zero or more
#'   times, or one or more times, respectively
#' - specify characters that should be present: a dot (`[.]`, `\\.` or, if
#'   `fixed` is `TRUE`, `.`), any digit (`[0-9]`), digits one to nine (`[1-9]`),
#'   characters `V` or `X`
#'
#' For example, a check that `x` contains only letters, numbers, dots and
#' underscores could be written as `grepl(pattern = "^[[:alnum:]._]+$", x = x)`.
#'
#' Multiple patterns can be combined using `|`, the normal operator indicating
#' [logical OR][|].
#'
#' ## Locales
#' A conservative check for names that are [syntactically valid][make.names()]
#' on all locales would
#' [only allow](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap03.html#tag_03_265)
#' unaccented letters from the
#' [basic Latin alphabet](https://en.wikipedia.org/wiki/ISO_basic_Latin_alphabet),
#' digits, dots and underscores.
#' Implementations of such a conservative check should use a literal string like
#' `[0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz._]` instead
#' of named character classes like `[:alnum:]._` or `[0-9A-Za-z._]` that also
#' depend on the locale, see the section 'Extended Regular Expressions' in
#' [regex].
#'
#' See [Encoding], [locales], [validUTF8()], section 'Details' of
#' `help("Comparison")`, section
#' [Locales](https://cran.r-project.org/doc/manuals/r-release/R-admin.html#Locales)
#' in the 'R Installation and Administration manual', and the Wikipedia articles
#' about [ASCII](https://en.wikipedia.org/wiki/ASCII) and
#' [UTF-8](https://en.wikipedia.org/wiki/UTF-8) for background on encodings and
#' character sets; and [regex] about regular expressions.
#'
#' See [iconv()] on conversions between encodings;
#' package [**stringi**](https://CRAN.R-project.org/package=stringi) for
#' facilities to process character strings;
#' `tools::showNonASCII()` to show non-ASCII bytes; and
#' [`janitor::make_clean_names()`](https://sfirke.github.io/janitor/reference/make_clean_names.html)
#' to transliterate non-ASCII characters.
#'
#' @seealso
#' Section 'Details' of [make.names()], section 'Names and Identifiers' of
#' [Quotes()], and the [\R FAQ about valid names](
#' https://CRAN.R-project.org/doc/manuals/R-FAQ.html#What-are-valid-names_003f)
#' on the syntactical validity of names.
#'
#' [Reserved] for the reserved words in \R that are not allowed as names.
#'
#' [names()] to get or set object names; [make.unique()] to make unique names;
#' [`janitor::make_clean_names()`](https://sfirke.github.io/janitor/reference/make_clean_names.html)
#' to adjust names;
#' [`rlang::names_inform_repair()`](https://rlang.r-lib.org/reference/names_inform_repair.html)
#' for a method to report name changes if old and new names are provided.
#'
#' @family
#' collections of checks on type and length
#'
#' @examples
#' valid_names <- c("a", "b2a")
#' all_names(x = valid_names) # TRUE
#' all_names(x = c(valid_names, valid_names[1L])) # FALSE: duplicated name
#'
#' invalid_names <- c("a", "ab#cd", "", "for", "..", "..23")
#' # Syntactically invalid names: the character '#' makes names
#' # invalid, '""' is an empty name, 'for', '..', and '..23' are
#' # reserved words.
#' all_names(x = invalid_names) # FALSE
#'
#' # Names that have been made valid are suspicious
#' # (but make.names() does not adjust ".." or "..23"):
#' all_names(x = make.names(invalid_names)) # FALSE
#'
#' # Suspicious names generate FALSE:
#' all_names(x = c("e.2", "a.1b", ".TRUE", "..22c", "a...2",
#'                 "V3", "X.2", "X0...11", "X0.3", "X3"))
#'
#' all_names(x = "abc_def") # TRUE: 'all_names()' allows underscores
#'
#' # FALSE because names() on an object without names returns NULL:
#' all_names(x = names(1:3))
#'
#' all_names(13) # FALSE: 'x' is not a character vector
#'
#' @export
all_names <- function(x) {
  # empty strings and 'NA_character_' are catched below as syntactically invalid
  if(!all_characters(x, allow_empty = TRUE, allow_NA = TRUE)) {
    warning("Input to 'x' is not a character vector: ", paste_quoted(x))
    return(FALSE)
  }

  substitute_x <- substitute(x)
  warn_text <- character(0)
  suggest_make_names <- FALSE

  if(anyDuplicated(x) != 0L) {
    bool_dupl <- duplicated(x)
    warn_text <- c(warn_text,
                   paste0("occur more than once: ",
                          paste_quoted(unique(x[bool_dupl])))
    )
    suggest_make_names <- TRUE
    x <- x[!bool_dupl]
  }

  # Notes:
  # - Argument 'unique' of make.names() is 'FALSE' because
  #   duplicated names have been catched and removed above.
  # - make.names() replaces empty names ('""') with "X",
  #   so there is no need to separately check for these.
  out_make_names <- make.names(x, unique = FALSE)
  # 'is.na(x)' prevents getting 'NA' as result of the inequality
  # test if 'x' contains NAs, see section 'Details' in help('==').
  bool_invalid <- is.na(x) | x != out_make_names
  if(any(bool_invalid)) {
    warn_text <- c(warn_text,
                   paste0("are syntactically invalid: ",
                          paste_quoted(x[bool_invalid])))
    suggest_make_names <- TRUE
    x <- x[!bool_invalid]
  }

  # Names that consist of only dots or of two dots followed by a number (i.e.,
  # pattern '..1', '..2', '..3', etc.), are reserved words, see help(Reserved).
  # They are considered invalid by vctrs::vec_as_names(x, repair = "universal")
  # but not by make.names(). The code for the second part of 'pattern' was taken
  # from vctrs:::two_to_three_dots().
  bool_patterndots <- grepl(pattern = "^[.]+$|^[.][.][1-9][0-9]*$", x = x)
  warn_mknm_dots <- character(0)
  if(any(bool_patterndots)) {
    warn_text <- c(warn_text,
                   paste0("consist of only dots or of two dots followed",
                          " by a number, which are reserved words: ",
                          paste_quoted(x[bool_patterndots])))
    x <- x[!bool_patterndots]
    warn_mknm_dots <- paste0("\n(it does not adjust names that consist of",
                             " only dots or of two dots followed by a number)")
  }

  # Names are suspicious if they contain a dot, consist of 'V' followed by a
  # number, or start with an X followed by a name that would be syntactically
  # invalid on its own, see 'Details'.
  bool_suspicious <- grepl(pattern = "[.]|^V[1-9][0-9]*$", x = x)
  bool_x <- grepl(pattern = "^X", x = x)
  if(any(bool_x)) {
    x_trailing <- substring(text = x, first = 2L)
    bool_x[x_trailing == make.names(x_trailing)] <- FALSE
    bool_suspicious[bool_x] <- TRUE
  }

  if(any(bool_suspicious)) {
    warn_text <- c(warn_text,
                   paste0("are suspicious: ",
                          paste_quoted(x[bool_suspicious])))
  }

  if(length(warn_text) > 0L) {
    warn_text <- paste("Names", paste(warn_text, collapse = "; and "))
  }

  if(suggest_make_names) {
    name_x <- deparse1(substitute_x)
    warn_text <- paste0(
      warn_text, ".\nUse '", # Only propose assignment if a single name was used
      if(is.name(substitute_x)) {paste0(name_x, " <- ")}, "make.names(", name_x,
      ", unique = TRUE)' to create unique, syntactically valid names",
      warn_mknm_dots)
  }

  # Another early return occurs if 'x' is not a character vector
  if(length(warn_text) > 0L) {
    warning(warn_text, "!")
    return(FALSE)
  }

  TRUE
}
