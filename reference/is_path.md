# Check that x is a Valid Path

Check that `x` is a valid path, possibly containing a valid filename.

## Usage

``` r
is_path(x, require_sep = TRUE)
```

## Arguments

- x:

  object to check.

- require_sep:

  should `x` include a file separator? Ignored if `x` is `"."` or
  `".."`.

## Value

`TRUE` or `FALSE` indicating if `x` is a valid path, possibly containing
a valid filename.

## Details

`is_path()` is intended to be used to check for valid paths before
creating a directory or a file. Therefore it imposes the following
restrictions:

- `x` should be a non-empty [character
  string](https://jessealderliesten.github.io/checkinput/reference/all_characters.md)

- `x` should end in a slash if it is only a volume name: `C:\`, **not**
  `C:`

- `x` should **not** contain the characters `"`, `*`, `?`, `|`, `<`,
  `>`, nor any of the control characters (`[:cntrl:]`, see
  [regex](https://rdrr.io/r/base/regex.html))

- `x` should **not** contain colons (`:`) other than to indicate volume
  names like `C:\`)

- path components (i.e., parts separated by file separators `/` or `\\`)
  should **not** be the Windows-reserved terms `CON`, `PRN`, `AUX`,
  `NUL`, `COM<non-zero digit>`, `LPT<non-zero digit>`, case-insensitive
  variants of these names, or these names followed by an extension

- path components should **not** end with a space

- path components should **not** end with a dot, with the exception of
  `"."` and `".."` that are allowed as first component to indicate the
  [working directory](https://rdrr.io/r/base/getwd.html) and the parent
  directory, respectively

- If `x` contains a file extension (or compression extension, the
  current implementation does not distinguish those from each other),
  the part after the last slash is considered the filename, which
  **should** adhere to the restrictions listed above (although it
  **may** contain the Windows-reserved terms listed above), and in
  addition should **not** start with a space or a hyphen (`-`), **nor**
  end with a slash or backslash

These restrictions on `x` consider characters and path components that
are **not** allowed in Windows and thus would lead to an error when used
to create a directory or file; characters that are silently removed in
Windows and thus would lead to a mismatch between the created directory
and the returned path when used to create a directory; and characters
that might give problems when used in the shell.

`is_path()` is lenient with respect to file separators, i.e., `/` or
`\\`:

- `x` does **not** have to contain any file separator if `require_sep`
  is `FALSE`, such that `is_path(x, require_sep = FALSE)` can be used to
  check that `x` ending in a file extension only contains characters
  allowed in a filename

- `x` might contain trailing file separators if it does **not** end in a
  file extension, although these trailing file separators might be
  ignored or removed in some operations, e.g., they are removed by
  [`file.path()`](https://rdrr.io/r/base/file.path.html) and
  [`fs::path()`](https://fs.r-lib.org/reference/path.html)

- `x` might contain successive file separators e.g., `//` or `\\\\`:
  these should be treated by the operating system as if they were only a
  single file separator

`is_path()` does **not** check that the path in `x` points to an
existing file or folder, **nor** that such a file or folder can be
created.

## Notes on Paths

### Slashes

The file separator is a backslash (`\`) on Windows but a forward slash
(`/`) on other operating systems: use
[`file.path()`](https://rdrr.io/r/base/file.path.html) or
[`fs::path()`](https://fs.r-lib.org/reference/path.html) to construct
paths in a platform-independent way and
[`.Platform$file.sep`](https://rdrr.io/r/base/Platform.html) to get the
file separator used on the current platform.

Furthermore, the backslash is also used as an [escape
character](https://rdrr.io/r/base/regex.html) in R, such that
backslashes need to be escaped in R code by doubling them. Use `cat(x)`
to omit the escape characters to see how `x` would be printed.

### Dots

The [working directory](https://rdrr.io/r/base/getwd.html) can be
indicated by a single dot (`"."`) and the parent directory can be
indicated by two dots (`".."`). `checkinput::is_path()` only allows
those in the first path component.

**relative** paths start from the [working
directory](https://rdrr.io/r/base/getwd.html). In contrast, **absolute**
paths start from the root directory and thus give the complete path,
such that the path still points to the same directory if the working
directory changes.

### Normalisation

Paths can be normalised, e.g., through
[`normalizePath()`](https://rdrr.io/r/base/normalizePath.html) or
[`fs::path_norm()`](https://fs.r-lib.org/reference/path_math.html)
(which is also called by
[`fs::path_abs()`](https://fs.r-lib.org/reference/path_math.html)). On
case-insensitive file systems, this also adjusts the case to match names
of directories that are already present.

## Programming Notes

The output of [`tempdir()`](https://rdrr.io/r/base/tempfile.html) during
[`R CMD checks`](https://r-pkgs.org/R-CMD-check.html) on MacOS contains
successive forward slashes (e.g.,
`/var/<...>/T//RtmpxC2Fyl/working_dir/RtmpdnqgUR`) which in earlier
versions of `is_path()` (then in package
[**progutils**](https://jessealderliesten.github.io/progutils/)) led to
spurious warnings about duplicated file separators.

## References

- 'Naming files, paths, and namespaces' from
  [Microsoft](https://learn.microsoft.com/en-us/windows/win32/fileio/naming-a-file)

- Entries
  [Filename](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap03.html#tag_03_146),
  [Portable
  filenames](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap03.html#tag_03_264)
  and
  [Pathname](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap03.html#tag_03_254)
  from the Posix standard
  [POSIX.1-2024](https://pubs.opengroup.org/onlinepubs/9799919799/)

- 'Comparison of file systems' from
  [Wikipedia](https://en.wikipedia.org/wiki/Comparison_of_file_systems)

## See also

[`fs::path()`](https://fs.r-lib.org/reference/path.html) to construct
file paths in a platform-independent way;
[`fs::path_abs()`](https://fs.r-lib.org/reference/path_math.html) to
make paths absolute and normalised;
[`fs::path_math()`](https://fs.r-lib.org/reference/path_math.html) for
even more operations on paths;
[`fs::path_sanitize()`](https://fs.r-lib.org/reference/path_sanitize.html)
to **remove** invalid characters from potential paths

[`progutils::create_file_path()`](https://jessealderliesten.github.io/progutils/reference/create_file_path.html)
to create a file path, creating the directory if it does not yet exist;
[`progutils::create_dir()`](https://jessealderliesten.github.io/progutils/reference/create_dir.html)
to create a directory if it does not yet exist

[`progutils::get_file_path()`](https://jessealderliesten.github.io/progutils/reference/get_file_path.html)
to check if a file exists and is a unique match to a pattern, and
[`fs::file_exists()`](https://fs.r-lib.org/reference/file_access.html)
and [`list.files()`](https://rdrr.io/r/base/list.files.html) (which
**includes** directories in its output) to do so without checking they
are a unique match to a pattern;
[`file.info()`](https://rdrr.io/r/base/file.info.html),
[`file.access()`](https://rdrr.io/r/base/file.access.html),
[`utils::file_test()`](https://rdrr.io/r/utils/filetest.html) and their
documentation on checking existence, permissions, and other information
about files or directories

Section [Paths in the
shell](https://jessealderliesten.github.io/checkrpkgs/articles/git_github.html#paths-in-the-shell)
in the vignette *Git and GitHub* of package **checkrpkgs** on paths and
file separators in the [shell](https://happygitwithr.com/shell):
`vignette("git_github", package = "checkrpkgs")`.

Other collections of checks on type and length:
[`all_characters()`](https://jessealderliesten.github.io/checkinput/reference/all_characters.md),
[`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md),
[`is_logical()`](https://jessealderliesten.github.io/checkinput/reference/is_logical.md),
[`is_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
[`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md),
[`is_zerolength()`](https://jessealderliesten.github.io/checkinput/reference/is_zerolength.md)

## Examples

``` r
is_path(getwd()) # TRUE
#> [1] TRUE
is_path(fs::path_wd("abcd")) # TRUE
#> [1] TRUE
is_path(fs::path_wd("ab|cd")) # FALSE, warning about '|'
#> Warning: Used as.vector(x, mode = "character") to convert 'x' of type character to a vector
#> Warning: 'fs::path_wd("ab|cd")' should not contain '"', '*', '?', '|', '<' or '>':
#> '/home/runner/work/checkinput/checkinput/docs/reference/ab|cd'
#> [1] FALSE

is_path(fs::path_wd("abcd.txt")) # TRUE
#> [1] TRUE
is_path(fs::path_wd("abcd.txt.gz")) # TRUE
#> [1] TRUE
is_path(fs::path_wd("abcd.gz")) # TRUE
#> [1] TRUE

# ':' is only allowed in the first path component
is_path("D:/") # TRUE
#> [1] TRUE
is_path(fs::path_wd("ab:cd")) # FALSE, warning about ':'
#> Warning: Used as.vector(x, mode = "character") to convert 'x' of type character to a vector
#> Warning: Components 9 of 'fs::path_wd("ab:cd")' should not contain ':':
#> '/home/runner/work/checkinput/checkinput/docs/reference/ab:cd'
#> [1] FALSE
is_path(fs::path_wd("ab:cd.txt")) # FALSE, warning about ':'
#> Warning: Used as.vector(x, mode = "character") to convert 'x' of type character to a vector
#> Warning: Components 9 of 'fs::path_wd("ab:cd.txt")' should not contain ':':
#> '/home/runner/work/checkinput/checkinput/docs/reference/ab:cd.txt'
#> Warning: Used as.vector(x, mode = "character") to convert 'x' of type character to a vector
#> Warning: The filename ('ab:cd.txt') in 'fs::path_wd("ab:cd.txt")' should not contain ':':
#> '/home/runner/work/checkinput/checkinput/docs/reference/ab:cd.txt'
#> [1] FALSE

# Other illegal characters are not allowed
# in either paths or filenames
is_path(fs::path_wd("ab|cd")) # FALSE, warning about '|'
#> Warning: Used as.vector(x, mode = "character") to convert 'x' of type character to a vector
#> Warning: 'fs::path_wd("ab|cd")' should not contain '"', '*', '?', '|', '<' or '>':
#> '/home/runner/work/checkinput/checkinput/docs/reference/ab|cd'
#> [1] FALSE
is_path(fs::path_wd("ab|cd.txt")) # FALSE, warning about '|'
#> Warning: Used as.vector(x, mode = "character") to convert 'x' of type character to a vector
#> Warning: 'fs::path_wd("ab|cd.txt")' should not contain '"', '*', '?', '|', '<' or '>':
#> '/home/runner/work/checkinput/checkinput/docs/reference/ab|cd.txt'
#> [1] FALSE
```
