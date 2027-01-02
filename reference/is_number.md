# Check that x Contains Numbers

Check that `x` is a [numeric](https://rdrr.io/r/base/numeric.html)
vector of the correct length with numbers of the correct
[sign](https://rdrr.io/r/base/sign.html).

## Usage

``` r
is_number(
  x,
  allow_zerolength = FALSE,
  allow_NA = FALSE,
  allow_NaN = FALSE,
  arg = "x",
  call = match.call()
)

all_numbers(
  x,
  allow_zerolength = FALSE,
  allow_NA = FALSE,
  allow_NaN = FALSE,
  arg = "x",
  call = match.call()
)

is_nonnegative(
  x,
  allow_zerolength = FALSE,
  allow_NA = FALSE,
  allow_NaN = FALSE,
  arg = "x",
  call = match.call()
)

all_nonnegative(
  x,
  allow_zerolength = FALSE,
  allow_NA = FALSE,
  allow_NaN = FALSE,
  arg = "x",
  call = match.call()
)

is_positive(
  x,
  allow_zerolength = FALSE,
  allow_NA = FALSE,
  allow_NaN = FALSE,
  arg = "x",
  call = match.call()
)

all_positive(
  x,
  allow_zerolength = FALSE,
  allow_NA = FALSE,
  allow_NaN = FALSE,
  arg = "x",
  call = match.call()
)
```

## Arguments

- x:

  object to check.

- allow_zerolength:

  `TRUE` or `FALSE`: allow
  [zero-length](https://jessealderliesten.github.io/checkinput/reference/is_zerolength.md)
  `x` of the correct [type](https://rdrr.io/r/base/typeof.html)?

- allow_NA:

  `TRUE` or `FALSE`: allow [`NA`](https://rdrr.io/r/base/NA.html) of the
  correct [type](https://rdrr.io/r/base/typeof.html) in `x`?

- allow_NaN:

  `TRUE` or `FALSE`: allow
  [`NaN`](https://rdrr.io/r/base/is.finite.html) in `x`?

- arg:

  the name of the argument the invalid input was supplied to.

- call:

  the call that generated the invalid input. This is intended to be the
  call that was entered by the user instead of the final call in which
  invalid input was encountered. **No** warning is issued when invalid
  input is encountered but `call` is
  [NULL](https://rdrr.io/r/base/NULL.html).

## Value

`TRUE` or `FALSE`

## Details

`is_number()`, `all_numbers()`, `all_nonnegative()` and
`is_nonnegative()` return `TRUE` for zero, whereas `is_positive()` and
`all_positive()` return `FALSE` for zero.

`is_number()`, `is_nonnegative()`, and `is_positive()` return `TRUE` for
`x` with length one. `all_numbers()`, `all_nonnegative()` and
`all_positive()` return `TRUE` for `x` with length larger than zero.

All these functions return `TRUE`:

- for numeric-type
  [zero-length](https://jessealderliesten.github.io/checkinput/reference/is_zerolength.md)
  `x` if `allow_zerolength` is `TRUE`.

- for `-Inf` and [`Inf`](https://rdrr.io/r/base/is.finite.html) if it
  has the correct sign

- for [`NA_integer_`](https://rdrr.io/r/base/NA.html) and `NA_real_` if
  `allow_NA` is `TRUE`. Even then these functions return `FALSE` for
  `NA_complex_` because that is
  [`complex`](https://rdrr.io/r/base/complex.html) instead of
  [`numeric`](https://rdrr.io/r/base/numeric.html).

- for [`NaN`](https://rdrr.io/r/base/is.finite.html) (which is
  `numeric`, despite meaning 'not a number') if `allow_NaN` is `TRUE`.

All these functions return **`FALSE`** for
[complex](https://rdrr.io/r/base/complex.html) numbers.

## Programming Notes

[`is.numeric()`](https://rdrr.io/r/base/numeric.html) returns `TRUE` if
its input is of [type](https://rdrr.io/r/base/typeof.html)
[`double`](https://rdrr.io/r/base/double.html) or
[`integer`](https://rdrr.io/r/base/integer.html), i.e., a floating-point
number such as `3.2` or an integer such as `3L`, respectively, and is
**not** a factor. In contrast, `class(x) == "numeric"` (or, more robust,
`inherits(x = x, what = "numeric")`) returns `TRUE` if the
[class](https://rdrr.io/r/base/class.html) of `x` is `numeric`, which is
the case for floating-point numbers but not for integers that have class
`integer`, see the 'Note on names' in
[`help("is.numeric")`](https://rdrr.io/r/base/numeric.html) and section
['class, type, and
mode'](https://jessealderliesten.github.io/checkinput/articles/type_coercion.html#class-type-and-mode)
in vignette *type_coercion*:
[`vignette("type_coercion", package = "checkinput")`](https://jessealderliesten.github.io/checkinput/articles/type_coercion.md).

## See also

[`is_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md)
and
[`all_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md)
to check if numbers are nearly equal to natural numbers

Other collections of checks on type:
[`all_characters()`](https://jessealderliesten.github.io/checkinput/reference/all_characters.md),
[`has_type()`](https://jessealderliesten.github.io/checkinput/reference/has_type.md),
[`is_factor()`](https://jessealderliesten.github.io/checkinput/reference/is_factor.md),
[`is_logical()`](https://jessealderliesten.github.io/checkinput/reference/is_logical.md)

Other collections of checks on content:
[`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md),
[`is_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
[`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md)

## Examples

``` r
is_number(x = 1) # TRUE
#> [1] TRUE
is_number(x = 3.14) # TRUE
#> [1] TRUE
is_number(x = Inf) # TRUE
#> [1] TRUE
is_number(x = c(1, 2)) # FALSE: length '2' instead of '1'
#> Warning: Input 'c(1, 2)' to argument 'x' has length '2' instead of '1'.
#> This invalid input occurred in the call 'is_number(x = c(1, 2))'
#> [1] FALSE
all_numbers(x = c(1, 2)) # TRUE
#> [1] TRUE
is_number(x = "a") # FALSE: type 'character' instead of 'numeric'
#> Warning: Input '"a"' to argument 'x' has type 'character' instead of being 'numeric'.
#> This invalid input occurred in the call 'is_number(x = "a")'
#> [1] FALSE

is_number(x = numeric(0), allow_zerolength = FALSE) # FALSE: length '0'
#> Warning: Input 'numeric(0)' to argument 'x' has length '0' while 'allow_zerolength' is 'FALSE'.
#> This invalid input occurred in the call 'is_number(x = numeric(0), allow_zerolength = FALSE)'
#> [1] FALSE
is_number(x = numeric(0), allow_zerolength = TRUE) # TRUE
#> [1] TRUE

is_number(x = NA_real_, allow_NA = FALSE) # FALSE
#> Warning: Input 'NA_real_' to argument 'x' contains 'NA' while 'allow_NA' is 'FALSE'.
#> This invalid input occurred in the call 'is_number(x = NA_real_, allow_NA = FALSE)'
#> [1] FALSE
is_number(x = NA_real_, allow_NA = TRUE) # TRUE
#> [1] TRUE
# FALSE: type 'character' instead of 'numeric':
is_number(x = NA_character_, allow_NA = TRUE)
#> Warning: Input 'NA_character_' to argument 'x' has type 'character' instead of being 'numeric'.
#> This invalid input occurred in the call 'is_number(x = NA_character_, allow_NA = TRUE)'
#> [1] FALSE
# FALSE, need allow_NaN = TRUE to allow NaN:
is_number(x = NaN, allow_NA = TRUE)
#> Warning: Input 'NaN' to argument 'x' contains 'NaN' while 'allow_NaN' is 'FALSE'.
#> This invalid input occurred in the call 'is_number(x = NaN, allow_NA = TRUE)'
#> [1] FALSE
is_number(x = NaN, allow_NaN = TRUE) # TRUE
#> [1] TRUE

all_numbers(matrix(2)) # FALSE: dimensions (1, 1) instead of 'NULL'
#> Warning: Input 'structure(2, dim = c(1L, 1L))' to argument 'x' has dimensions 'c(1L, 1L)' instead of 'NULL'.
#> This invalid input occurred in the call 'all_numbers(x = matrix(2))'
#> [1] FALSE
all_numbers(data.frame(2)) # FALSE: type 'list' instead of 'numeric'
#> Warning: Input 'structure(list(X2 = 2), class = "data.frame", row.names = c(NA, -1L))' to argument 'x' has type 'list' instead of being 'numeric'.
#> This invalid input occurred in the call 'all_numbers(x = data.frame(2))'
#> [1] FALSE

is_nonnegative(x = 3) # TRUE
#> [1] TRUE
is_nonnegative(x = 0) # TRUE
#> [1] TRUE
all_nonnegative(x = c(3, 0)) # TRUE
#> [1] TRUE
all_nonnegative(x = numeric(0), allow_zerolength = TRUE) # TRUE
#> [1] TRUE

is_positive(x = 3) # TRUE
#> [1] TRUE
is_positive(x = 0) # FALSE: contains non-positive numbers
#> Warning: Input '0' to argument 'x' contains non-positive numbers.
#> This invalid input occurred in the call 'is_positive(x = 0)'
#> [1] FALSE
all_positive(x = c(3, 4)) # TRUE
#> [1] TRUE
all_positive(x = c(3, 0)) # FALSE: contains non-positive numbers
#> Warning: Input 'c(3, 0)' to argument 'x' contains non-positive numbers.
#> This invalid input occurred in the call 'all_positive(x = c(3, 0))'
#> [1] FALSE
```
