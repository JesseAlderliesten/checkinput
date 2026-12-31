
# checkinput

<!-- badges: start -->

![](https://img.shields.io/github/r-package/v/JesseAlderliesten/checkinput?color=blue)
[![R-CMD-check](https://github.com/JesseAlderliesten/checkinput/actions/workflows/check-standard.yaml/badge.svg)](https://github.com/JesseAlderliesten/checkinput/actions/workflows/check-standard.yaml)
[![R-CMD-check-no-suggests](https://github.com/JesseAlderliesten/checkinput/actions/workflows/check-no-suggests.yaml/badge.svg)](https://github.com/JesseAlderliesten/checkinput/actions/workflows/check-no-suggests.yaml)
<!-- badges: end -->

With **checkinput**, you can write concise, flexible checks for input to
[R](https://www.r-project.org/) functions.

## Installation

Visit the [**checkinput**
website](https://jessealderliesten.github.io/checkinput/) to explore the
package, or install **checkinput** [from
GitHub](https://github.com/JesseAlderliesten/checkinput) using the
following R code:

``` r
if(!requireNamespace("remotes")) {
  install.packages(pkgs = "remotes")
}
remotes::install_github(repo = "JesseAlderliesten/checkinput",
                        upgrade = FALSE, build_vignettes = TRUE, lib = NULL)
```

For more information about installing and configuring R, see my package
[**checkrpkgs**](https://jessealderliesten.github.io/checkrpkgs/).

## Example

Say you want to collect information on people’s hobbies through an R
function in which it is optional for them to provide their name. With
**checkinput**, you could write a function like `list_hobbies()`:

``` r
list_hobbies <- function(name, age, hobbies) {
  stopifnot(is_character(name, allow_empty = TRUE, allow_NA = TRUE),
            is_nonnegative(age), all_characters(hobbies))
  list(name = name, age = age, hobbies = hobbies)
}
```

The checks inside `stopifnot()` ensure that `name` contains a single
character string that might be empty (`""`) or `NA_character_`; `age`
contains a single non-negative number; `hobbies` contains at least one
character string and does not contain empty strings or `NA`s.

The base R equivalent of `list_hobbies()` would require much more code
to check the input, increasing the chance of coding errors and making it
more difficult to read:

``` r
list_hobbies_base <- function(name, age, hobbies) {
  stopifnot(is.character(name), is.null(dim(name)), length(name) == 1L,
            is.numeric(age), is.null(dim(age)), length(age) == 1L,
            !is.na(age), age >= 0L,
            is.character(hobbies), is.null(dim(hobbies)), length(hobbies) > 0L,
            all(nzchar(hobbies, keepNA = FALSE)), !anyNA(hobbies))
  list(name = name, age = age, hobbies = hobbies)
}
```

If the input passes all checks, both functions produce the same output:

``` r
library(checkinput)
hobbies_John <- c("books", "construction sets")
John_checkinput <- list_hobbies(name = "John", age = 25, hobbies = hobbies_John)
John_base <- list_hobbies_base(name = "John", age = 25, hobbies = hobbies_John)
identical(John_checkinput, John_base)
#> [1] TRUE

hobbies_baby <- "drinking milk"
baby_checkinput <- list_hobbies(name = "", age = 0, hobbies = hobbies_baby)
baby_base <- list_hobbies_base(name = "", age = 0, hobbies = hobbies_baby)
identical(baby_checkinput, baby_base)
#> [1] TRUE
```

When a check fails, an error indicates the offending argument, and a
warning indicates what feature of the input should be adjusted to make
the test pass:

``` r
library(checkinput)
try(list_hobbies(name = "John", age = 25, hobbies = c(hobbies_John, "")))
#> Warning: Input 'c("books", "construction sets", "")' to argument 'x' contains empty characters while 'allow_empty' is 'FALSE'.
#> This invalid input occurred in the call 'all_characters(x = hobbies)'
#> Error in list_hobbies(name = "John", age = 25, hobbies = c(hobbies_John,  : 
#>   all_characters(hobbies) is not TRUE
try(list_hobbies(name = "", age = -1, hobbies = hobbies_baby))
#> Warning: Input '-1' to argument 'x' contains negative numbers.
#> This invalid input occurred in the call 'is_nonnegative(x = age)'
#> Error in list_hobbies(name = "", age = -1, hobbies = hobbies_baby) : 
#>   is_nonnegative(age) is not TRUE
```

## Function overview

**checkinput** contains check functions that can be divided into groups
based on the kind of **input** to `x` for which they return `TRUE`:

- zero-length values: `is_zerolength()`
- logical values: `is_logical()`
- factors: `is_factor()`
- characters: `is_character()`, `all_characters()`, `is_path()`,
  `all_names()`
- numbers: `is_number()`, `all_numbers()`, `is_nonnegative()`,
  `all_nonnegative()`, `is_positive()`, `all_positive()`,
  `is_natural()`, `all_natural()`
- any object: `has_dim()`, `has_type()`

The check functions return either `TRUE` or `FALSE` and do **not** throw
errors for any input to `x`. Errors **are** thrown about invalid input
to other arguments, e.g., when a value other than `TRUE` or `FALSE` is
used for argument `allow_NA`. In addition, the check functions issue
warnings when returning `FALSE`, indicating what feature of the input
led them to return `FALSE` and how that should be adjusted to make them
return `TRUE`.

**checkinput** also contains utility-functions:

- `make_natural()` which returns a natural number if the input is nearly
  equal to such a number. `make_natural(x)` **does** throw an error if
  `x` is not a natural number according to `is_natural(x)` or
  `all_natural(x)`
- `paste_quoted()` to concatenate input to a character string with
  quoted elements
- `warn_invalid()` to indicate what part of the input is invalid and
  explain how that should be adjusted

## Vignettes

**checkinput** contains a [vignette explaining the design
choices](https://jessealderliesten.github.io/checkinput/articles/design_choices.html),
which also shows how to get a named boolean vector indicating for each
element of `x` if it is `TRUE` or `FALSE` according to the check
functions:\
`vignette("design_choices", package = "checkinput")`.

**checkinput** also contains a [vignette about type
coercion](https://jessealderliesten.github.io/checkinput/articles/type_coercion.html)
in relation to checking function input:\
`vignette("type_coercion", package = "checkinput")`.

## License

This project is licensed under the terms of the [MIT
License](LICENSE.md).

## Citation

    To cite package 'checkinput' in publications use:

      Alderliesten J (2026). _checkinput: Check Function Input_. R package
      version 1.10.0, <https://github.com/JesseAlderliesten/checkinput>.

    A BibTeX entry for LaTeX users is

      @Manual{,
        title = {checkinput: Check Function Input},
        author = {Jesse Alderliesten},
        year = {2026},
        note = {R package version 1.10.0},
        url = {https://github.com/JesseAlderliesten/checkinput},
      }

## Contact

Please open a [GitHub
issue](https://github.com/JesseAlderliesten/checkinput/issues) if you
have suggestions to improve **checkinput**.

## Similar packages

With the functions of **checkinput** you can use arguments to specify if
special values like `NA` and zero-length values should be allowed. In
contrast, functions in similar R packages require different functions to
include such special values, making them less flexible. Nevertheless,
the following similar packages are worth looking into:

- [**arkhe**](https://CRAN.R-project.org/package=arkhe): tools for
  cleaning rectangular data
- [**assertable**](https://CRAN.R-project.org/package=assertable):
  verbose assertions for tabular data (data.frames and data.tables)
- [**assertthat**](https://CRAN.R-project.org/package=assertthat): easy
  pre and post assertions
- [**checkmate**](https://CRAN.R-project.org/package=checkmate): fast
  and versatile argument checks
- [**chk**](https://CRAN.R-project.org/package=chk): check user-supplied
  function arguments
- [**erify**](https://CRAN.R-project.org/package=erify): check arguments
  and generate readable error messages
- [**rlang**](https://rlang.r-lib.org/): functions for base types and
  core R and ‘tidyverse’ features
- [**testthat**](https://testthat.r-lib.org/reference/index.html): unit
  testing for R
