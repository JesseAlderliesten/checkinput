# Explain Why Input is Invalid

Explain Why Input is Invalid

## Usage

``` r
warn_invalid(x, arg = "x", text = character(0), call = match.call())
```

## Arguments

- x:

  the invalid input.

- arg:

  the name of the argument the invalid input was supplied to.

- text:

  a [character
  string](https://jessealderliesten.github.io/checkinput/reference/all_characters.md)
  describing why the input is invalid, or `character(0)`.

- call:

  the call that generated the invalid input. This is intended to be the
  call that was entered by the user instead of the final call in which
  invalid input was encountered. **No** warning is issued when invalid
  input is encountered but `call` is
  [NULL](https://rdrr.io/r/base/NULL.html).

## Value

A list containing the input, returned
[invisibly](https://rdrr.io/r/base/invisible.html).

## Details

A [warning](https://rdrr.io/r/base/warning.html) is issued indicating
the invalid input, the argument to which it was supplied, and the call
the user entered that ultimately led to the invalid input. If `text` is
not `character(0)`, it is included to describe why the input is invalid.

## See also

Other collections of utility functions:
[`is_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
[`paste_quoted()`](https://jessealderliesten.github.io/checkinput/reference/paste_quoted.md)

## Examples

``` r
h <- 3
is_character(allow_N = TRUE, x = h) # FALSE
#> Warning: Input '3' to argument 'x' is numeric with type 'double' instead of 'character'.
#> This invalid input occurred in the call 'is_character(x = h, allow_NA = TRUE)'
#> [1] FALSE
all_characters(allow_N = TRUE, x = h) # FALSE
#> Warning: Input '3' to argument 'x' is numeric with type 'double' instead of 'character'.
#> This invalid input occurred in the call 'all_characters(x = h, allow_NA = TRUE)'
#> [1] FALSE

k <- "a"
try(is_character(allow_N = NA, x = k)) # Error
#> Warning: Input 'NA' to argument 'allow_NA' contains 'NA' while 'allow_NA' is 'FALSE'.
#> This invalid input occurred in the call 'is_character(x = k, allow_NA = NA)'
#> Error in all_characters(x, allow_empty = allow_empty, allow_zerolength = allow_zerolength,  : 
#>   is_logical(allow_NA, arg = "allow_NA", call = call) is not TRUE
try(all_characters(allow_N = NA, x = k)) # Error
#> Warning: Input 'NA' to argument 'allow_NA' contains 'NA' while 'allow_NA' is 'FALSE'.
#> This invalid input occurred in the call 'all_characters(x = k, allow_NA = NA)'
#> Error in all_characters(allow_N = NA, x = k) : 
#>   is_logical(allow_NA, arg = "allow_NA", call = call) is not TRUE

m <- NA
try(is_character(allow_zerolength = TRUE, allow_empty = h, x = m)) # Error
#> Warning: Input '3' to argument 'allow_empty' is numeric with type 'double' instead of 'logical'.
#> This invalid input occurred in the call 'is_character(x = m, allow_empty = h, allow_zerolength = TRUE)'
#> Error in all_characters(x, allow_empty = allow_empty, allow_zerolength = allow_zerolength,  : 
#>   is_logical(allow_empty, arg = "allow_empty", call = call) is not TRUE
```
