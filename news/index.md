# Changelog

## checkinput 2.0.0

#### Breaking changes

- Check functions return on the first issue they encounter and issue a
  warning indicating what feature led them to return `FALSE`
- [`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md):
  - remove argument `allow_underscore`
  - improve and simplify warnings: no longer propose assignment to a
    character string `"a" <- make.names("a", ...)`; rephrase warning
    `are duplicated` to `occur more than once`; issue the same warning
    for names consisting of only dots and for names consisting of two
    dots followed by a number; show `""` in its original position
    without pointing out they are empty quotes
- [`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md):
  more consistent warnings.
- [`is_zerolength()`](https://jessealderliesten.github.io/checkinput/reference/is_zerolength.md):
  gain argument `invert` to check that the length of `x` is **not**
  zero.
- [`paste_quoted()`](https://jessealderliesten.github.io/checkinput/reference/paste_quoted.md):
  use an updated version and move the full version to package
  **progutils**.

#### Added functions

- [`all_positive()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)
  analogous to
  [`is_positive()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)
- [`has_dim()`](https://jessealderliesten.github.io/checkinput/reference/has_dim.md)
  to check that `x` has the correct dimensions, or has no dimensions
- [`has_type()`](https://jessealderliesten.github.io/checkinput/reference/has_type.md)
  to check that `x` has the correct type, also allowing ‘types’
  `numeric` and `factor`.
- [`is_factor()`](https://jessealderliesten.github.io/checkinput/reference/is_factor.md)
  to check that `x` is a valid factor with only allowed values in its
  levels.
- [`warn_invalid()`](https://jessealderliesten.github.io/checkinput/reference/warn_invalid.md)
  to indicate what feature of the input is invalid.

## checkinput 1.10.0

#### Breaking changes

- [`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md):
  `NULL` and `character(0)` input to `x` get the same warning as
  non-character input.
- [`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md):
  no longer warn about relative path of the form `D:path` or `d:path`:
  the alternatives `D:./path` or `d:./path` suggested by the ‘Note’ in
  [`file.create()`](https://rdrr.io/r/base/files.html) are themselves
  not valid according to
  [`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md).
- [`paste_quoted()`](https://jessealderliesten.github.io/checkinput/reference/paste_quoted.md):
  lists (including data frames) and matrices are valid input to `x`. Use
  the `type` instead of the `class` for zero-length input and `NA`s,
  consistent with `progutils::vect_to_char()`. Update warnings. Remove
  obsolete part of documentation about error on extraneous arguments.

## checkinput 1.9.1

#### Miscellaneous

- Get rid of calls to
  [`is.atomic()`](https://rdrr.io/r/base/is.recursive.html).

## checkinput 1.9.0

#### Breaking changes

- [`is_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
  [`all_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
  and
  [`make_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md):
  large overhaul. Remove arguments `allow_Inf` and `large_as_double` and
  never consider `Inf` or numbers larger than `.Machine$integer.max` a
  natural number. Replace argument `strict` by `include_zero`.

## checkinput 1.8.0

#### Breaking changes

- [`is_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
  [`all_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
  and
  [`make_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md):
  add arguments `allow_Inf` and `allow_NaN` to allow positive `Inf` and
  `NaN` in `x`, respectively.

## checkinput 1.7.0

#### Breaking changes

- [`is_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
  [`all_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
  and
  [`make_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md):
  values are larger than `.Machine$integer.max` are considered natural
  numbers if they differ less than `tol` from those numbers instead of
  considered not to be natural numbers.
  [`make_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md)
  returns `x` containing such large values as type `double` if the added
  argument `large_as_double` is `TRUE` and coerces them to `NA_integer_`
  if `large_as_double` is `FALSE`, both with a warning.
- [`is_logical()`](https://jessealderliesten.github.io/checkinput/reference/is_logical.md):
  show valid values more clearly inside
  [`stopifnot()`](https://rdrr.io/r/base/stopifnot.html) (which changes
  the errors).

## checkinput 1.6.0

#### Breaking changes

- Check functions no longer require `x` to be atomic.
- [`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md):
  rename argument `allow_underscores` to the singular
  `allow_underscore`.

#### Documentation

- Mention **rlang** and **testthat** in section `Similar packages` in
  the README.
- Document that
  [`is_character()`](https://jessealderliesten.github.io/checkinput/reference/all_characters.md)
  and
  [`all_characters()`](https://jessealderliesten.github.io/checkinput/reference/all_characters.md)
  return `FALSE` for factors.

## checkinput 1.5.2

#### Documentation

- Show overview of types, modes and classes in vignette *Type coercion*.
- Various stylistic changes.
- Prune the NEWS file.

## checkinput 1.5.0

#### Breaking changes

- Add dependency **utils** to `Suggests` because it is used to show
  session info in the vignette on type coercion.
- [`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md):
  use
  [`paste_quoted()`](https://jessealderliesten.github.io/checkinput/reference/paste_quoted.md)
  to print `x` in warnings.

#### Miscellaneous

- [`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md):
  in the ‘Note on paths’, describe the difference between absolute and
  relative paths, how to use dots in paths, and normalisation of paths.

## checkinput 1.4.0

#### Breaking changes

- [`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md),
  [`all_numbers()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md),
  [`is_nonnegative()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md),
  [`all_nonnegative()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md),
  and
  [`is_positive()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)
  only allow `TRUE` or `FALSE` for arguments other than `x`, as was
  always documented, instead of returning `NA` for `x = numeric(0)` and
  `x = NA_<type>` if `allow_zerolength` or `allow_NA` were `numeric(0)`,
  respectively.

#### Miscellaneous

- The documentation for
  [`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md)
  is clearer about what would be a conservative check for names that are
  valid on all locales. The pattern used by
  [`data.frame()`](https://rdrr.io/r/base/data.frame.html) to name
  unnamed columns is now correctly described.
- The used version of **roxygen2** increased from 8.0.0 to 8.1.0.

## checkinput 1.3.0

#### Breaking changes

- `paste_quoted`: add argument `collapse` to be able separate the quoted
  elements by newlines instead of by commas.

## checkinput 1.2.0

#### Breaking changes

- [`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md):
  colons are only allowed in the first path component. File names should
  not end with a slash or backslash. Paths should end in a slash if they
  only are volume names. Relative paths like `"D:ab/c"` are not allowed.

## checkinput 1.1.0

#### Breaking changes

- Dependency **fs**: require minimum version 1.2.4 because `path_wd()`
  is used.

## checkinput 1.0.0

#### Documentation

- Update `NEWS`.
- Add links to license and citation files.

## checkinput 0.12.0

#### Breaking changes

- [`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md):
  add argument `require_sep` to facilitate checking filenames.
- Remove dependency **progutils** from `Suggests` to prevent dependency
  conflicts because **progutils** itself depends on **checkinput**.

## checkinput 0.11.0

#### Breaking changes

- Rename argument `allow_zero_length` to `allow_zerolength`.

## checkinput 0.10.0

#### Breaking changes

- Add dependency **progutils** with minimum version 0.0.4 to `Suggests`
  because it is used in the documentation.

#### Bugfixes

- `is_path("C:")` would warn that filename should not contain `:`.

## checkinput 0.9.0

#### Breaking changes

- Add dependency **fs** to `Imports` because it is used in
  [`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md).
- [`paste_quoted()`](https://jessealderliesten.github.io/checkinput/reference/paste_quoted.md)
  now accepts atomic non-vector objects such as the output of
  [`fs::path()`](https://fs.r-lib.org/reference/path.html).

#### Added functions

- [`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md):
  move from package **progutils** to **checkinput**. Rename argument
  `path` to `x`. Warn and return `FALSE` instead of throwing an error if
  `path` is not a valid path. Not allow filenames to start with a
  hyphen. Not warn about duplicated file separators or pointing to
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html).

## checkinput 0.8.0

#### Breaking changes

- [`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md):
  include the used call instead of hardcoded `x` in suggestions to make
  names valid.
- Rename argument `allow_zero` to `allow_zero_length`.

## checkinput 0.7.0

#### Breaking changes

- [`make_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md):
  change default `all` from `TRUE` to `FALSE` because it will be used
  more often with scalar input.

## checkinput 0.6.0

#### Breaking changes

- Use **roxygen2** version 8.0.0.
- Replace the non-exported function
  [`paste_quoted()`](https://jessealderliesten.github.io/checkinput/reference/paste_quoted.md)
  by the full function from `progutils::paste_quoted()` and export it.

## checkinput 0.5.0

#### Breaking changes

- Dependency **tinytest**: declare minimum version 1.4.1 to be able to
  use argument `strict` in `expect_message()` and `expect_warning()`.
- Remove the dependency on **vctrs** by hardcoding the output of the
  single remaining call to
  [`vctrs::vec_as_names()`](https://vctrs.r-lib.org/reference/vec_as_names.html)
  in a test for
  [`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md).

## checkinput 0.4.0

#### Breaking changes

- Minimum version of dependency **R** increased from 4.0.0 to 4.1.0 to
  pass the `R CMD check` on Ubuntu-latest: **rappdirs** and
  **rmarkdown** \> **bslib** \> **sass** \> **fs** need **R** with
  minimum version 4.1.
- [`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md):
  wrap text of warnings. Use `deparse1(substitute(x))` to get the
  offending values instead of literal `'x'` in the text of warnings or
  errors.
- [`is_nonnegative()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md),
  [`all_nonnegative()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md),
  [`is_positive()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md):
  call
  [`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)
  or
  [`all_numbers()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)
  followed by `all(x >= 0, na.rm = TRUE)` or `all(x > 0, na.rm = TRUE)`
  for more succinct and uniform code.

## checkinput 0.3.0

#### Breaking changes

- Depend on **R** with minimum version 4.0.0 to be able to use
  [`deparse1()`](https://rdrr.io/r/base/deparse.html).

#### Added functions

- [`make_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md):
  use
  [`is_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md)
  or
  [`all_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md)
  to round values, while throwing an error if appropriate. Use
  `deparse1(substitute(x))` to get the offending values instead of
  literal `'x'` in errors.

## checkinput 0.2.0

#### Breaking changes

- [`all_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md):
  `tol` should be smaller than `0.5`. Add argument `allow_zero` with
  default `FALSE`, in contrast to the previous implicit default `TRUE`.

#### Added functions

- `is_natural`: as
  [`all_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md)
  but test if `x` has a length of at most one.

## checkinput 0.0.6

#### Breaking changes

- Add dependency **vctrs** to `Suggests` because it is used in
  documentation of
  [`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md).
- [`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md):
  remove argument `allow_susp` and never allows suspicious names; check
  for suspicious names that might have been created by
  [`data.frame()`](https://rdrr.io/r/base/data.frame.html) or
  [`vctrs::vec_as_names()`](https://vctrs.r-lib.org/reference/vec_as_names.html);
  consider the reserved words `...` and `..1` invalid; make existing
  checks more specific: check that names which apparently have been made
  valid indeed contain an invalid part, and that the first digit of
  numbers added to duplicated names is non-zero.
- [`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)
  and derived functions gain arguments `allow_zero`, `allow_NA` and
  `allow_NaN` (with default `FALSE`, in contrast to the previously
  implicit `TRUE`), to resolve the contradiction that using
  [`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)
  returned `TRUE` for these values but using them in conditional
  statements led to `logical(0)` and thus to an error.

## checkinput 0.0.4

#### Breaking changes

- Functions now allow objects with dimensions as input to `x` but return
  `FALSE` for them, as well as for non-atomic input.
- Simplify
  [`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md)
  by removing checking for non-ASCII characters and never allow names
  that are duplicated or consist only of dots.
