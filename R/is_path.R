#' Check that x is a Valid Path
#'
#' Check that `x` is a valid path, possibly containing a valid filename.
#'
#' @inheritParams is_logical x
#' @inheritParams warn_invalid arg call
#' @param require_sep should `x` include a file separator? Ignored if `x` is
#' `"."` or `".."`.
#'
#' @details
#' `is_path()` is intended to be used to check for valid paths before creating a
#' directory or a file. Therefore it imposes the following restrictions:
#'
#' - `x` should be a non-empty [character string][is_character()]
#' - `x` should end in a slash if it is only a volume name: `C:\`, **not** `C:`
#' - `x` should **not** contain the characters `"`, `*`, `?`, `|`, `<`, `>`, nor
#'   any of the control characters (`[:cntrl:]`, see [regex])
#' - `x` should **not** contain colons (`:`) other than to indicate volume names
#'   like `C:\`)
#' - path components (i.e., parts separated by file separators `/` or `\\`)
#'   should **not** be the Windows-reserved terms `CON`, `PRN`, `AUX`, `NUL`,
#'   `COM<non-zero digit>`, `LPT<non-zero digit>`, case-insensitive variants of
#'   these names, or these names followed by an extension
#' - path components should **not** end with a space
#' - path components should **not** end with a dot, with the exception of `"."`
#'   and `".."` that are allowed as first component to indicate the
#'   [working directory][getwd()] and the parent directory, respectively
#' - If `x` contains a file extension (or compression extension, the current
#'   implementation does not distinguish those from each other), the part after
#'   the last slash is considered the filename, which **should** adhere to the
#'   restrictions listed above (although it **may** contain the Windows-reserved
#'   terms listed above), and in addition should **not** start with a space or a
#'   hyphen (`-`), **nor** end with a slash or backslash
#'
#' These restrictions on `x` consider characters and path components that are
#' **not** allowed in Windows and thus would lead to an error when used to
#' create a directory or file; characters that are silently removed in Windows
#' and thus would lead to a mismatch between the created directory and the
#' returned path when used to create a directory; and characters that might give
#' problems when used in the shell.
#'
#' `is_path()` is lenient with respect to file separators, i.e., `/` or `\\`:
#'
#' -  `x` does **not** have to contain any file separator if `require_sep` is
#'   `FALSE`, such that `is_path(x, require_sep = FALSE)` can be used to check
#'   that `x` ending in a file extension only contains characters allowed in a
#'   filename
#' - `x` might contain trailing file separators if it does **not** end in a
#'   file extension, although these trailing file separators might be ignored
#'   or removed in some operations, e.g., they are removed by [file.path()] and
#'   [fs::path()]
#' - `x` might contain successive file separators e.g., `//` or `\\\\`: these
#'   should be treated by the operating system as if they were only a single
#'   file separator
#'
#' `is_path()` does **not** check that the path in `x` points to an existing
#' file or folder, **nor** that such a file or folder can be created.
#'
#' @returns
#' `TRUE` or `FALSE`
#'
#' @section Notes on Paths:
#'
#' ## Slashes
#' The file separator is a backslash (`\`) on Windows but a forward slash (`/`)
#' on other operating systems: use [file.path()] or [fs::path()] to construct
#' paths in a platform-independent way and [`.Platform$file.sep`][.Platform] to
#' get the file separator used on the current platform.
#'
#' Furthermore, the backslash is also used as an [escape character][regex] in
#' \R, such that backslashes need to be escaped in \R code by doubling them. Use
#' `cat(x)` to omit the escape characters to see how `x` would be printed.
#'
#' ## Dots
#' The [working directory][getwd()] can be indicated by a single dot (`"."`) and
#' the parent directory can be indicated by two dots (`".."`).
#' `checkinput::is_path()` only allows those in the first path component.
#'
#' **relative** paths start from the [working directory][getwd()]. In contrast,
#' **absolute** paths start from the root directory and thus give the complete
#' path, such that the path still points to the same directory if the working
#' directory changes.
#'
#' ## Normalisation
#' Paths can be normalised, e.g., through [normalizePath()] or [fs::path_norm()]
#' (which is also called by [fs::path_abs()]). On case-insensitive file systems,
#' this also adjusts the case to match names of directories that are already
#' present.
#'
#' @section Programming Notes:
#' The output of [tempdir()] during
#' [`R CMD checks`](https://r-pkgs.org/R-CMD-check.html) on MacOS contains
#' successive forward slashes (e.g.,
#' `/var/<...>/T//RtmpxC2Fyl/working_dir/RtmpdnqgUR`) which in earlier versions
#' of [checkinput::is_path()] (then in package
#' [**progutils**](https://jessealderliesten.github.io/progutils/)) led to
#' spurious warnings about duplicated file separators.
#'
#' @section References:
#' - 'Naming files, paths, and namespaces' from
#'   [Microsoft](https://learn.microsoft.com/en-us/windows/win32/fileio/naming-a-file)
#' - Entries
#'   [Filename](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap03.html#tag_03_146),
#'   [Portable filenames](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap03.html#tag_03_264)
#'   and
#'   [Pathname](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap03.html#tag_03_254)
#'   from the Posix standard
#'   [POSIX.1-2024](https://pubs.opengroup.org/onlinepubs/9799919799/)
#' - 'Comparison of file systems' from
#'   [Wikipedia](https://en.wikipedia.org/wiki/Comparison_of_file_systems)
#'
#' @seealso
#' [fs::path()] to construct file paths in a platform-independent way;
#' [fs::path_abs()] to make paths absolute and normalised;
#' [fs::path_math()] for even more operations on paths;
#' [fs::path_sanitize()] to **remove** invalid characters from potential paths
#'
#' [`progutils::create_file_path()`](https://jessealderliesten.github.io/progutils/reference/create_file_path.html)
#' to create a file path, creating the directory if it does not yet exist;
#' [`progutils::create_dir()`](https://jessealderliesten.github.io/progutils/reference/create_dir.html)
#' to create a directory if it does not yet exist
#'
#' [`progutils::get_file_path()`](https://jessealderliesten.github.io/progutils/reference/get_file_path.html)
#' to check if a file exists and is a unique match to a pattern, and
#' [fs::file_exists()] and [list.files()] (which **includes** directories in its
#' output) to do so without checking they are a unique match to a pattern;
#' [file.info()], [file.access()], [utils::file_test()] and their documentation
#' on checking existence, permissions, and other information about files or
#' directories
#'
#' Section
#' [Paths in the shell](https://jessealderliesten.github.io/checkrpkgs/articles/git_github.html#paths-in-the-shell)
#' in the vignette *Git and GitHub* of package
#' **checkrpkgs** on paths and file separators in the
#' [shell](https://happygitwithr.com/shell):
#' `vignette("git_github", package = "checkrpkgs")`.
#'
#' @family
#' collections of checks on type and length
#'
#' @examples
#' is_path(getwd()) # TRUE
#' is_path(fs::path_wd("abcd")) # TRUE
#' is_path(fs::path_wd("ab|cd")) # FALSE, warning about '|'
#'
#' is_path(fs::path_wd("abcd.txt")) # TRUE
#' is_path(fs::path_wd("abcd.txt.gz")) # TRUE
#' is_path(fs::path_wd("abcd.gz")) # TRUE
#'
#' # ':' is only allowed in the first path component
#' is_path("D:/") # TRUE
#' is_path(fs::path_wd("ab:cd")) # FALSE, warning about ':'
#' is_path(fs::path_wd("ab:cd.txt")) # FALSE, warning about ':'
#'
#' # Other illegal characters are not allowed
#' # in either paths or filenames
#' is_path(fs::path_wd("ab|cd")) # FALSE, warning about '|'
#' is_path(fs::path_wd("ab|cd.txt")) # FALSE, warning about '|'
#'
#' @export
is_path <- function(x,
                    require_sep = TRUE,
                    arg = "x",
                    call = match.call()) {
  stopifnot(is_logical(require_sep, arg = "require_sep", call = call))
  name_x <- paste_quoted(deparse(substitute(x, env = sys.frame(1L))))
  warning_path_comps <- paste0("path components in ", name_x, " should not")
  warning_filenames <- paste0("filenames in ", name_x, " should not")

  if(!is_character(x, arg = arg, call = call)) {
    return(FALSE)
  }

  if(grepl(pattern = "^.:$", x = x)) {
    if(!is.null(call)) {
      warn_invalid(x,
                   arg = arg,
                   text = paste0("the path should end in a slash if it is only",
                                 " a volume name"),
                   call = call)
    }
    return(FALSE)
  }

  if(grepl(pattern = '["*?|<>]', x = x)) {
    if(!is.null(call)) {
      warn_invalid(x,
                   arg = arg,
                   text = paste0("the path should not contain '\"', '*',",
                                 " '?', '|', '<' or '>'"),
                   call = call)
    }
    return(FALSE)
  }

  # "[[:cntrl:]]" matches the control characters, see help("regex")
  if(grepl(pattern = "[[:cntrl:]]", x = x)) {
    if(!is.null(call)) {
      warn_invalid(x,
                   arg = arg,
                   text = "the path should not contain control characters",
                   call = call)
    }
    return(FALSE)
  }

  windows_reserved <- c("aux", paste0("com", 1:9), "con", paste0("lpt", 1:9),
                        "nul", "prn")
  # Notes:
  # - split(x = x, f = c("/", "\\")) does not work
  #   because that recycles 'split' along 'x'
  # - fs::path_split() removes successive and trailing slashes before splitting.
  #   That is not a problem because such slashes are allowed by 'is_path()'
  #   because the operating system should ignore those anyway.
  path_comp <- fs::path_split(path = x)[[1]]
  if(any(windows_reserved %in% tolower(path_comp))) {
    if(!is.null(call)) {
      warn_invalid(x = x,
                   arg = arg,
                   text = paste0(warning_path_comps,
                                 " be Windows-reserved terms"),
                   call = call)
    }
    return(FALSE)
  }

  ind_colon <- grep(pattern = ":", x = path_comp, fixed = TRUE)
  # colons are allowed in the first path component
  if(any(ind_colon > 1L)) {
    if(!is.null(call)) {
      warn_invalid(x,
                   arg = arg,
                   text = paste0(warning_path_comps, " contain ':'"),
                   call = call)
    }
    return(FALSE)
  }

  bool_path_dot <- endsWith(path_comp, suffix = ".")
  # "." and ".." are allowed as first path component to denote
  # the working directory and the parent directory, respectively
  if(bool_path_dot[1] && path_comp[1] %in% c(".", "..")) {
    bool_path_dot[1] <- FALSE
  }
  if(any(bool_path_dot | endsWith(path_comp, suffix = " "))) {
    if(!is.null(call)) {
      warn_invalid(x,
                   arg = arg,
                   text = paste0(warning_path_comps,
                                 " end with ' ' (i.e., a space) or '.'"),
                   call = call)
    }
    return(FALSE)
  }

  if(require_sep &&
     !(x %in% c(".", "..")) &&
     !grepl(pattern = "\\\\|/", x = x)) {
    if(!is.null(call)) {
      warn_invalid(x = x,
                   arg = arg,
                   text = paste0(name_x, " should contain file separators",
                                 " ('/' or '\\') if 'require_sep' is 'TRUE')"),
                   call = call)
    }
    return(FALSE)
  }

  filename <- basename(x)
  file_ext <- fs::path_ext(path = filename)
  filename_no_ext <- fs::path_ext_remove(path = filename)
  has_file_ext <- (length(file_ext) != 0L && nzchar(file_ext)) ||
    # fs::path() needed because fs::path_ext_remove() tidies the path
    fs::path(filename) != filename_no_ext ||
    # Catch case where filename ends in a dot (e.g., "ff..txt") on Windows with
    # R 4.1.0: modified from fs::path_ext_remove() to only remove a single dot
    grepl(pattern = "\\.([^.]+)$", x = filename, perl = TRUE)

  if(has_file_ext) {
    if(endsWith(x, suffix = "/") || endsWith(x, suffix = "\\")) {
      if(!is.null(call)) {
        warn_invalid(x,
                     arg = arg,
                     text = paste0(warning_filenames,
                                   " end with a slash or backslash:\n",
                                   paste_quoted(filename)),
                     call = call)
      }
      return(FALSE)
    }

    if(length(filename_no_ext) == 0L || !nzchar(filename_no_ext)) {
      if(!is.null(call)) {
        warn_invalid(
          x = x,
          arg = arg,
          text = paste0(
            "filenames without extension in ", name_x, " should not be empty:\n",
            paste_quoted(filename_no_ext), ".\n\nThis is probably caused by a",
            " bug in 'checkinput::is_path()'.\nTo resolve it, please report",
            " it by opening a new issue at",
            "\n'https://github.com/JesseAlderliesten/checkinput/issues' with",
            " a copy of this\nwarning message and the following suggestion for",
            " the package maintainer:\nare functions that check for the",
            " presence of file extensions looking for a\ndifferent pattern",
            " than functions that remove these extensions?"
          ),
          call = call)
      }
      return(FALSE)
    }

    if(startsWith(filename, prefix = " ") ||
       startsWith(filename, prefix = "-")) {
      if(!is.null(call)) {
        warn_invalid(x,
                     arg = arg,
                     text = paste0(warning_filenames,
                                   " start with ' ' (i.e., a space) or '-':\n",
                                   paste_quoted(filename)),
                     call = call)
      }
      return(FALSE)
    }

    if(grepl(pattern = ":", x = filename, fixed = TRUE)) {
      if(!is.null(call)) {
        warn_invalid(x,
                     arg = arg,
                     text = paste0(warning_filenames, " contain ':':\n",
                                   paste_quoted(filename)),
                     call = call)
      }
      return(FALSE)
    }

    filename_dot <- !(filename %in% c(".", "..")) &&
      (endsWith(filename_no_ext, suffix = ".") ||
         # To catch filenames ending in a dot, e.g., "ff..txt": modified
         # from fs::path_ext_remove() to only remove a single dot
         endsWith(
           sub(pattern = "\\.([^.]+)$", replacement = "", x = filename,
               perl = TRUE),
           suffix = "."))

    if(endsWith(filename_no_ext, suffix = " ") ||
       endsWith(filename_no_ext, suffix = ".") ||
       filename_dot) {
      if(!is.null(call)) {
        warn_invalid(x = x,
                     arg = arg,
                     text = paste0(warning_filenames, " end with ' ' (i.e., a",
                                   " space) or '.' before their extension:\n",
                                   paste_quoted(filename_no_ext)),
                     call = call)
      }
      return(FALSE)
    }
  }

  TRUE
}
