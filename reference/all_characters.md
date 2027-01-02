# Check that x is Character

Check that `x` is a [character
vector](https://rdrr.io/r/base/character.html) of the correct length
with only allowed values.

## Usage

``` r
all_characters(
  x,
  allow_empty = FALSE,
  allow_zerolength = FALSE,
  allow_NA = FALSE,
  arg = "x",
  call = match.call()
)

is_character(
  x,
  allow_empty = FALSE,
  allow_zerolength = FALSE,
  allow_NA = FALSE,
  arg = "x",
  call = match.call()
)
```

## Arguments

- x:

  object to check.

- allow_empty:

  `TRUE` or `FALSE`: allow empty strings (`""`) in `x`?

- allow_zerolength:

  `TRUE` or `FALSE`: allow
  [zero-length](https://jessealderliesten.github.io/checkinput/reference/is_zerolength.md)
  `x` of the correct [type](https://rdrr.io/r/base/typeof.html)?

- allow_NA:

  `TRUE` or `FALSE`: allow [`NA`](https://rdrr.io/r/base/NA.html) of the
  correct [type](https://rdrr.io/r/base/typeof.html) in `x`?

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

`is_character()` and `all_characters()` return `TRUE` for empty strings
(`""`) if `allow_empty` is `TRUE`, and for
[`NA_character_`](https://rdrr.io/r/base/NA.html) if `allow_NA` is
`TRUE`. They return `FALSE` for
[factor](https://rdrr.io/r/base/factor.html)s, see the last `Example`.

`is_character()` returns `TRUE` for `x` with length one and
`all_characters()` returns `TRUE` for `x` with length larger than zero.
Both functions return `TRUE` for character-type zero-length `x` if
`allow_zerolength` is `TRUE`.

## See also

Other collections of checks on type:
[`has_type()`](https://jessealderliesten.github.io/checkinput/reference/has_type.md),
[`is_factor()`](https://jessealderliesten.github.io/checkinput/reference/is_factor.md),
[`is_logical()`](https://jessealderliesten.github.io/checkinput/reference/is_logical.md),
[`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)

## Examples

``` r
is_character("a") # TRUE
#> [1] TRUE
is_character(c("a", "b")) # FALSE: length '2' instead of '1'
#> Warning: Input 'c("a", "b")' to argument 'x' has length '2' instead of '1'.
#> This invalid input occurred in the call 'is_character(x = c("a", "b"))'
#> [1] FALSE
all_characters(c("a", "b")) # TRUE
#> [1] TRUE
is_character(2) # FALSE: type 'double' instead of 'character'
#> Warning: Input '2' to argument 'x' is numeric with type 'double' instead of 'character'.
#> This invalid input occurred in the call 'is_character(x = 2)'
#> [1] FALSE
is_character(NA_character_, allow_NA = FALSE) # FALSE: 'NA' while 'allow_NA' is 'FALSE'
#> Warning: Input 'NA_character_' to argument 'x' contains 'NA' while 'allow_NA' is 'FALSE'.
#> This invalid input occurred in the call 'is_character(x = NA_character_, allow_NA = FALSE)'
#> [1] FALSE
is_character(NA_character_, allow_NA = TRUE) # TRUE
#> [1] TRUE
is_character(NA, allow_NA = TRUE) # FALSE: type 'logical' instead of 'character'
#> Warning: Input 'NA' to argument 'x' has type 'logical' instead of 'character'.
#> This invalid input occurred in the call 'is_character(x = NA, allow_NA = TRUE)'
#> [1] FALSE
is_character(factor("a")) # FALSE: type 'integer' instead of 'character'
#> Warning: Input 'structure(1L, levels = "a", class = "factor")' to argument 'x' is a factor instead of having type 'character'.
#> This invalid input occurred in the call 'is_character(x = factor("a"))'
#> [1] FALSE
all_characters(data.frame("a")) # FALSE: type 'list' instead of 'character'
#> Warning: Input 'structure(list(X.a. = "a"), class = "data.frame", row.names = c(NA, -1L))' to argument 'x' has type 'list' instead of 'character'.
#> This invalid input occurred in the call 'all_characters(x = data.frame("a"))'
#> [1] FALSE
all_characters(matrix("a")) # FALSE: dimensions (1, 1) instead of 'NULL'
#> Warning: Input 'structure("a", dim = c(1L, 1L))' to argument 'x' has dimensions 'c(1L, 1L)' instead of 'NULL'.
#> This invalid input occurred in the call 'all_characters(x = matrix("a"))'
#> [1] FALSE
```
