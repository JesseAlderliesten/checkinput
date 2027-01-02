# Check that x Has the Correct Type

Check that `x` has the correct type, also allowing 'types' `numeric` and
`factor`.

## Usage

``` r
has_type(x, type, factors_are_integer = FALSE, arg = "x", call = match.call())
```

## Arguments

- x:

  object to check.

- type:

  [character
  string](https://jessealderliesten.github.io/checkinput/reference/all_characters.md)
  indicating the desired type of `x`, see 'Details'.

- factors_are_integer:

  `TRUE` or `FALSE`: allow [factor](https://rdrr.io/r/base/factor.html)s
  in `x` if `type` is [integer](https://rdrr.io/r/base/integer.html)?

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

`type` is used in the sense of
[`typeof()`](https://rdrr.io/r/base/typeof.html), with additional
'types' `numeric` (`TRUE` for `x` of
[type](https://rdrr.io/r/base/typeof.html)
[integer](https://rdrr.io/r/base/integer.html) or
[double](https://rdrr.io/r/base/double.html)) and `factor` (`TRUE` for
[factor](https://rdrr.io/r/base/factor.html)s). In addition,
`has_type(x, type = "integer", ...)` only returns `TRUE` for
[factor](https://rdrr.io/r/base/factor.html)s if `factors_are_integer`
is `TRUE`.

## See also

Other collections of checks on type:
[`all_characters()`](https://jessealderliesten.github.io/checkinput/reference/all_characters.md),
[`is_factor()`](https://jessealderliesten.github.io/checkinput/reference/is_factor.md),
[`is_logical()`](https://jessealderliesten.github.io/checkinput/reference/is_logical.md),
[`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)

## Examples

``` r
has_type(x = 3L, type = "integer") # TRUE
#> [1] TRUE
has_type(x = 3L, type = "numeric") # TRUE
#> [1] TRUE
has_type(x = 3L, type = "double") # FALSE: 'integer' instead of 'double'
#> Warning: Input '3L' to argument 'x' is numeric with type 'integer' instead of 'double'.
#> This invalid input occurred in the call 'has_type(x = 3L, type = "double")'
#> [1] FALSE
has_type(x = 3.2, type = "double") # TRUE
#> [1] TRUE
has_type(x = 3.2, type = "numeric") # TRUE
#> [1] TRUE

has_type(x = factor(3L), type = "factor") # TRUE
#> [1] TRUE
has_type(x = factor(3L), factors_are_integer = TRUE, type = "integer") # TRUE
#> [1] TRUE
has_type(x = factor(3L), factors_are_integer = FALSE, type = "integer") # FALSE
#> Warning: Input 'structure(1L, levels = "3", class = "factor")' to argument 'x' is a factor instead of having type 'integer' but not being a factor.
#> This invalid input occurred in the call 'has_type(x = factor(3L), type = "integer", factors_are_integer = FALSE)'
#> [1] FALSE

has_type(x = list(3L, 3.2), type = "list") # TRUE
#> [1] TRUE
```
