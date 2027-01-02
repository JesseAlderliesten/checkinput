# Check that x Has the Correct Dimensions

Check that x Has the Correct Dimensions

## Usage

``` r
has_dim(x, dim = NULL, arg = "x", call = match.call())
```

## Arguments

- x:

  object to check.

- dim:

  a [numeric
  vector](https://jessealderliesten.github.io/checkinput/reference/is_number.md)
  containing at least two elements indicating the desired
  [dimensions](https://rdrr.io/r/base/dim.html) of `x`, or
  [NULL](https://rdrr.io/r/base/NULL.html) to check that `x` does
  **not** have dimensions, i.e., that `x` is a vector.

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

## See also

Other collections of checks on length and dimensions:
[`is_zerolength()`](https://jessealderliesten.github.io/checkinput/reference/is_zerolength.md)

## Examples

``` r
has_dim(1:6, dim = NULL) # TRUE
#> [1] TRUE
has_dim(1:6, dim = c(1, 6)) # FALSE: 'NULL' instead of 'c(1, 6)'
#> Warning: Input '1:6' to argument 'x' has dimensions 'NULL' instead of 'c(1, 6)'.
#> This invalid input occurred in the call 'has_dim(x = 1:6, dim = c(1, 6))'
#> [1] FALSE
has_dim(matrix(1:6, nrow = 2), dim = c(2, 3)) # TRUE
#> [1] TRUE
has_dim(matrix(1:6, nrow = 2), dim = c(3, 2)) # FALSE: '2:3' instead of 'c(3, 2)'
#> Warning: Input 'structure(1:6, dim = 2:3)' to argument 'x' has dimensions '2:3' instead of 'c(3, 2)'.
#> This invalid input occurred in the call 'has_dim(x = matrix(1:6, nrow = 2), dim = c(3, 2))'
#> [1] FALSE
has_dim(matrix(1:6, nrow = 2)) # FALSE: '2:3' instead of 'NULL'
#> Warning: Input 'structure(1:6, dim = 2:3)' to argument 'x' has dimensions '2:3' instead of 'NULL'.
#> This invalid input occurred in the call 'has_dim(x = matrix(1:6, nrow = 2))'
#> [1] FALSE
```
