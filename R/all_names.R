#' Check that x Contains Syntactically Valid, Unadjusted Names
#'
#' Check that `x` is a [character vector][is.character()] with
#' [unique][make.unique()], syntactically valid names that do not suggest they
#' were adjusted or automatically created.
#'
#' @inheritParams is_logical x
#' @param allow_underscore `TRUE` or `FALSE`: allow underscores?
#'
#' @details
#'
#' ## Duplicated names
#' [Duplicated][duplicated()] names are not allowed by `all_names()` because \R
#' functions are not guaranteed to handle such names correctly. For example, not
#' all operations on [data frames][data.frame()] will preserve duplicated column
#' names.
#'
#' ## Syntactically valid names
#' Syntactically invalid names are not allowed by `all_names()` because
#' operations involving syntactically invalid names might, by definition, give
#' undocumented results.
#'
#' [Syntactically valid][make.names()] names only consist of letters, numbers,
#' dots and underscores; start with a letter, or with a dot not followed by a
#' number; and are not [reserved] words such as [`for`] or [`NA`]. The
#' definition of **letter** depends on the current [locale][locales], such that
#' names containing accented letters like `é` and letters that are only present
#' in some alphabets like the German Eszett are allowed by `all_names()` if
#' these characters are encoded in the used locale. See the 'Programming Notes'
#' on a stricter check that would not allow these characters.
#'
#' Names that consist of only dots, or consist of two dots followed by a number,
#' are not allowed by `all_names()`, nor by `vctrs::vec_as_names()`, even though
#' they are not adjusted by [make.names()]: they are [reserved] words.
#'
#' Names containing underscores (`_`) are by default **allowed** by `all_names()`
#' because names containing underscores are not syntactically invalid. However,
#' setting `allow_underscore` to `FALSE` to **not** allow such names is useful
#' to check that names do not contain underscores, for example if several names
#' will be concatenated to create an ID-tag, separating the names by underscores.
#'
#' ## Suspicious names
#' Suspicious names are not allowed by `all_names()`. A suspicious name is a
#' syntactically valid name that contains a pattern suggesting it originally was
#' syntactically invalid or not unique and has been **adjusted** into a
#' [unique][make.unique()], syntactically valid, name. Such adjustments usually
#' occur silently, for example when data is read into \R, such that it should
#' **not** be assumed that column names after reading data into \R are the same
#' as the column names before reading data into \R. The identification of
#' suspicious names is partly based on the assumption that names originally did
#' not contain dots, see the first item in the list below.
#'
#' `all_names()` **tries** to recognise adjustments made by [make.names()],
#' which is used by [data.frame()], [utils::read.csv()], and
#' `data.table::fread(x, header = TRUE, check.names = TRUE)`; and adjustments
#' made by `vctrs::vec_as_names(x, repair = "universal")`, which is used
#' throughout the [tidyverse](https://tidyverse.org/):
#' - adjustments to replace invalid characters (i.e., characters that are not a
#'   letter, number, dot or underscore):
#'   - `make.names()` and `vctrs::vec_as_names(x, repair = "universal")` replace
#'     such characters with a dot. Their identification by `all_names()` is
#'     based on the assumption that names originally did **not** contain dots,
#'     which is good practice preventing names containing a dot from being
#'     confused with [methods][UseMethod] used on [classed objects][is.object],
#'     even though that practice is not strictly followed in base \R, e.g., in
#'     the function name [data.frame()].
#' - adjustments to make duplicated names unique:
#'   - `make.names(x, unique = TRUE)` appends a dot followed by a number
#'   - `vctrs::vec_as_names(x, repair = "universal")` appends three dots
#'     followed by a number.
#'
#'   `make.names()` does **not** adjust the first instance of a duplicate,
#'   whereas `vctrs::vec_as_names()` **does** adjust it:
#'   `make.names(c("a", "b", "c", "b", "a"), unique = TRUE)` returns
#'   `c("a", "b", "c", "b.1", "a.1")`, whereas
#'   `vctrs::vec_as_names(c("a", "b", "c", "b", "a"), repair = "universal")`
#'   returns
#'   `c("a...1", "b...2", "c", "b...4", "a...5")`, with `...<number>` indicating
#'   the position in the vector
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
#'   It is **not** checked if a complete sequence of suspicious names is
#'   present, e.g., `V3` will be flagged as suspicious even if `V1` and `V2` are
#'   absent.
#'
#' @returns
#' `TRUE` or `FALSE`, indicating if `x` is a character vector that consists of
#' unique, syntactically valid names that do **not** consist of only dots or of
#' two dots followed by a number, and do **not** suggest they were adjusted or
#' automatically created.
#'
#' @section Programming Notes:
#'
#' ## regex patterns
#' The patterns used to identify suspicious names are created using
#' [regular expressions][base::regex] with the following elements:
#' - require a pattern to start at the beginning of a string (`^`) or reach the
#'   end of a string (`$`)
#' - specify characters that should be present: a dot (`\\.` or, if `fixed` is
#'   `TRUE`, `.`), an underscore (`_`), any digit (`[0-9]`), digits one to nine
#'   (`[1-9]`), characters `V` or `X`)
#' - indicate presence: present zero or more times (`*`); present one or more
#'   times (`+`)
#'
#' Multiple patterns can be combined using `|`, the normal operator indicating
#' [logical OR][|].
#'
#' ## Locales
#' A conservative check for names that are [syntactically valid][make.names] on
#' all locales would
#' [only allow](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap03.html#tag_03_265)
#' digits, unaccented letters from the
#' [basic Latin alphabet](https://en.wikipedia.org/wiki/ISO_basic_Latin_alphabet),
#' dots and underscores.
#' Implementations of such a conservative check should use a literal string like
#' `[0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz]` instead of
#' shorthands like `[:alnum:]` or `[0-9A-Za-z]` that also depend on the locale,
#' see the section 'Extended Regular Expressions' in [regex].
#'
#' See [Encoding], [locales], [validUTF8()], section 'Details' of
#' `help("Comparison")`, section
#' [Locales](https://cran.r-project.org/doc/manuals/r-release/R-admin.html#Locales)
#' in the 'R Installation and Administration manual', and the Wikipedia articles
#' about [ASCII](https://en.wikipedia.org/wiki/ASCII) and
#' [UTF-8](https://en.wikipedia.org/wiki/UTF-8) for background on encodings and
#' character sets; and [iconv()] on conversions between encodings.
#'
#' See
#' package [**stringi**](https://CRAN.R-project.org/package=stringi) that
#' provides facilities to process character strings;
#' `tools::showNonASCII()` to show non-ASCII bytes;
#' and `janitor::make_clean_names()` to transliterate non-ASCII characters.
#'
#' @seealso
#' Section 'Details' of [make.names()], section 'Names and Identifiers' of
#' [Quotes()], and the [\R FAQ about valid names](
#' https://CRAN.R-project.org/doc/manuals/R-FAQ.html#What-are-valid-names_003f)
#' on the syntactical validity of names.
#'
#' [names()] to get or set object names; `janitor::make_clean_names()` to adjust
#' names; `rlang::names_inform_repair()` for a method to report name changes if
#' old and new names are provided.
#'
#' @family
#' collections of checks on type and length
#'
#' @examples
#' all_names(x = c("a", "b2a")) # TRUE
#' all_names(x = c("a", "b2a", "a")) # FALSE: duplicated name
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
#' # FALSE: suspicious names
#' all_names(x = c("e.2", "a.1b", ".TRUE", "..22c", "a...2",
#'                 "V3", "X.2", "X0...11", "X0.3", "X3"))
#'
#' # FALSE: underscores:
#' all_names(x = "abc_def", allow_underscore = FALSE)
#' all_names(x = "abc_def", allow_underscore = TRUE) # TRUE
#'
#' # pass names() or colnames() used on an object
#' # without (column) names to all_names():
#' all_names(x = names(1:3)) # FALSE
#'
#' all_names(13) # FALSE: 'x' is not a character vector
#'
#' @export
all_names <- function(x, allow_underscore = TRUE) {
  stopifnot(is_logical(allow_underscore))

  name_x <- deparse1(substitute(x))
  length_name_x <- length(substitute(x))

  # 'NULL' is catched later on with an informative message
  if(!is.null(x) &&
     !all_characters(x, allow_empty = TRUE, allow_zerolength = TRUE, allow_NA = TRUE)) {
    warning("Input to 'x' is not a character vector: ", name_x)
    return(FALSE)
  }

  # Notes:
  # - Checking for zero-length 'x' should be done before removing any invalid
  #   or suspicious names because that can also lead to zero-length 'x'.
  warn_text_zerolength <- character(0)
  if(length(x) == 0L) {
    if(is.null(x)) {
      # Catch calls like all_names(colnames(letters[1:3])),
      # where colnames(letters[1:3]) gives NULL
      warn_text_zerolength <- paste0(
        "'x' (", name_x, ") is NULL: did you use names() or colnames() on an",
        " object without\n(column) names and passed the result to all_names()?")
    } else {
      warn_text_zerolength <- "x has length zero but is not NULL"
    }
  }

  bool_dupl <- FALSE
  warn_text <- character(0)
  suggest_make_names <- FALSE
  if(anyDuplicated(x) != 0L) {
    bool_dupl <- duplicated(x)
    warn_text <- c(
      warn_text,
      paste0("are duplicated: ", paste_quoted(unique(x[bool_dupl])))
    )
    suggest_make_names <- TRUE
    x <- x[!bool_dupl]
  }

  # Notes:
  # - Argument 'unique' of make.names() is 'FALSE' because
  #   duplicated names have been catched above.
  # - Argument 'allow_' of make.names() is 'TRUE' because
  #   names containing underscores will be catched below.
  # - make.names() replaces empty names ('""') with "X",
  #   so there is no need to separately check for these.
  # - Although make.names() replaces NAs in 'x' with "NA.", equality tests using
  #   '==' or '!=' on the NAs in 'x' will still return NA (see section 'Details'
  #   in ?'=='). Therefore argument 'na.rm' in any() is set to TRUE to prevent
  #   getting NA as condition and '|| any(bool_NA)' is used to catch the NAs.
  out_make_names <- make.names(x, unique = FALSE, allow_ = TRUE)
  bool_invalid <- x != out_make_names
  bool_NA <- is.na(x)
  if(any(bool_invalid, na.rm = TRUE) || any(bool_NA)) {
    bool_zchar_x <- !nzchar(x)
    bool_other_invalid <- bool_NA | (bool_invalid & !bool_zchar_x)
    invalid <- character(0)
    if(any(bool_other_invalid)) {
      invalid <- paste0(invalid, paste_quoted(x[bool_other_invalid]))
    }
    if(any(bool_zchar_x)) {
      invalid <- toString(c(invalid, "'\"\"' (i.e., an empty string)"))
    }
    warn_text <- c(warn_text, paste0("are syntactically invalid: ", invalid))
    suggest_make_names <- TRUE
    x <- x[!bool_invalid]
  }

  # Names that consist of only dots, or consist of two dots followed by only
  # digits (i.e., pattern '..1', '..2', '..3' etc), are reserved words (see
  # help(Reserved)). They are considered invalid by vctrs::vec_as_names(x,
  # repair = "universal") but not by make.names().
  warn_text_dots <- character(0)
  bool_onlydots <- grepl(pattern = "^\\.+$", x = x)
  if(any(bool_onlydots)) {
    warn_text_dots <- paste0("consist of only dots, which is a reserved word: ",
                             paste_quoted(x[bool_onlydots]))
    x <- x[!bool_onlydots]
  }

  # The code is taken from vctrs:::two_to_three_dots().
  bool_patterndots <- grepl(pattern = "^[.][.][1-9][0-9]*$", x = x)
  if(any(bool_patterndots)) {
    warn_text_dots <- c(
      warn_text_dots,
      paste0("consist of two dots followed by digits, which is a reserved word: ",
             paste_quoted(x[bool_patterndots])))
    x <- x[!bool_patterndots]
  }

  warn_text_underscores <- character(0)
  if(!allow_underscore) {
    bool_underscores <- grepl(pattern = "_", x = x, fixed = TRUE)
    if(any(bool_underscores)) {
      warn_text_underscores <- paste0(
        "contain underscores (which are not allowed if 'allow_underscore' is",
        " FALSE):\n", paste_quoted(x[bool_underscores]))
      suggest_make_names <- TRUE
      # Removing names that contain underscores because they are invalid,
      # and thus not suspicious, if 'allow_underscore' is FALSE.
      x <- x[!bool_underscores]
    }
  }

  warn_text <- c(warn_text, warn_text_underscores, warn_text_dots)

  # Names are suspicious if they contain a dot, consist of 'V' followed by a
  # number; or start with an X followed by a name that would be syntactically
  # invalid on its own, see 'Details'.
  bool_suspicious <- grepl(pattern = "^V[1-9][0-9]*$", x = x) |
    grepl(pattern = ".", x = x, fixed = TRUE)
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

  warn_text <- paste(c(warn_text_zerolength, warn_text), collapse = " and ")

  if(suggest_make_names) {
    note_dots <- paste(c("only dots", "two dots followed by digits")[
      c(any(bool_onlydots), any(bool_patterndots))], collapse = ", or ")
    # note_dots will be '""' which has length 1 if none is TRUE
    if(nchar(note_dots) > 0L) {
      note_dots <- paste0("\n(it does not adjust names that consist of ",
                          note_dots, ")")
    }

    if(allow_underscore) {
      warn_text <- paste0(
        warn_text, ".\nUse '",
        if(length_name_x == 1L) {
          paste0(name_x, " <- ")
        },
        "make.names(", name_x,
        ", unique = TRUE)' to create unique, syntactically valid names",
        if(length(warn_text_dots) > 0L) {
          note_dots
        },
        "!")
    } else {
      warn_text <- paste0(
        warn_text, ".\nUse '",
        if(length_name_x == 1L) {
          paste0(name_x, " <- ")
        },
        "make.names(", name_x,
        ", unique = TRUE, allow_ = FALSE)' to create unique,\nsyntactically",
        " valid names without underscores",
        if(length(warn_text_dots) > 0L) {
          note_dots
        }, "!")
    }
  }

  # Another early return occurs if 'x' is not a character vector and not NULL.
  if(length(warn_text) > 1L || nchar(warn_text) > 0L) {
    warning(x = warn_text)
    return(FALSE)
  }

  TRUE
}
