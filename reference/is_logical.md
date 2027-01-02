# Check that x is Logical

Check that `x` is a length-one
[logical](https://rdrr.io/r/base/logical.html) vector with only allowed
values.

## Usage

``` r
is_logical(
  x,
  allow_zerolength = FALSE,
  allow_NA = FALSE,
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

`is_logical()` returns `TRUE` if `x` is

- `TRUE`

- `FALSE`

- [`logical(0)`](https://jessealderliesten.github.io/checkinput/reference/is_zerolength.md)
  and `allow_zerolength` is `TRUE`

- logical-type [`NA`](https://rdrr.io/r/base/NA.html) and `allow_NA` is
  `TRUE`

Otherwise `FALSE` is returned, with warnings indicating the issues.

## See also

Other collections of checks on type:
[`all_characters()`](https://jessealderliesten.github.io/checkinput/reference/all_characters.md),
[`has_type()`](https://jessealderliesten.github.io/checkinput/reference/has_type.md),
[`is_factor()`](https://jessealderliesten.github.io/checkinput/reference/is_factor.md),
[`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)

## Examples

``` r
is_logical(TRUE) # TRUE
#> [1] TRUE
is_logical(c(TRUE, TRUE)) # FALSE: incorrect length
#> Warning: Input 'c(TRUE, TRUE)' to argument 'x' has length '2' instead of '1'.
#> This invalid input occurred in the call 'is_logical(x = c(TRUE, TRUE))'
#> [1] FALSE
is_logical(2) # FALSE: type 'double' instead of 'logical'
#> Warning: Input '2' to argument 'x' is numeric with type 'double' instead of 'logical'.
#> This invalid input occurred in the call 'is_logical(x = 2)'
#> [1] FALSE
is_logical(NA, allow_NA = FALSE) # FALSE: containing NAs
#> Warning: Input 'NA' to argument 'x' contains 'NA' while 'allow_NA' is 'FALSE'.
#> This invalid input occurred in the call 'is_logical(x = NA, allow_NA = FALSE)'
#> [1] FALSE
is_logical(NA, allow_NA = TRUE) # TRUE
#> [1] TRUE
is_logical(NA_character_, allow_NA = TRUE) # FALSE: type 'character' instead of 'logical'
#> Warning: Input 'NA_character_' to argument 'x' has type 'character' instead of 'logical'.
#> This invalid input occurred in the call 'is_logical(x = NA_character_, allow_NA = TRUE)'
#> [1] FALSE
is_logical(matrix(TRUE)) # FALSE: has non-NULL dimensions
#> Warning: Input 'structure(TRUE, dim = c(1L, 1L))' to argument 'x' has dimensions 'c(1L, 1L)' instead of 'NULL'.
#> This invalid input occurred in the call 'is_logical(x = matrix(TRUE))'
#> [1] FALSE
is_logical(data.frame(TRUE)) # FALSE: dimensions (1, 1) instead of 'NULL'
#> Warning: Input 'structure(list(TRUE. = TRUE), class = "data.frame", row.names = c(NA, -1L))' to argument 'x' has type 'list' instead of 'logical'.
#> This invalid input occurred in the call 'is_logical(x = data.frame(TRUE))'
#> [1] FALSE
```
