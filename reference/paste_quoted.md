# Quote and Concatenate to a String

Quote elements of a vector and concatenate the result to a single
character string.

## Usage

``` r
paste_quoted(x, collapse = ", ")
```

## Arguments

- x:

  Object to be converted to a single character string.

- collapse:

  Non-empty [character
  string](https://jessealderliesten.github.io/checkinput/reference/all_characters.md)
  used to separate the quoted elements of `x`.

## Value

A character string consisting of the elements of `x` surrounded by
single quotes, separated by the string given in `collapse`. See
'Details' on the handling of some special values in `x`.

## Details

[Lists](https://rdrr.io/r/base/list.html), objects with
non-[NULL](https://rdrr.io/r/base/NULL.html)
[dimensions](https://rdrr.io/r/base/dim.html), and
non-[vector](https://rdrr.io/r/base/vector.html) objects are converted
to a character vector through
[`as.vector(x = x, mode = "character")`](https://rdrr.io/r/base/vector.html),
with a warning unless `x` is a
[factor](https://rdrr.io/r/base/factor.html) and the coercion occurs
silently.

Some values are handled specially to print clearer:

- `NULL` is returned as `"'NULL'"`

- non-`NULL` zero-length objects are returned as `"'<type>(0)'"`, e.g.,
  `"'character(0)'"`; for `numeric(0)` this is `"'double(0)'"` and for
  `"factor()"` this is `integer(0)`

- logical `NA` is returned as `"'NA'"`

- non-logical `NA` is returned as `"'NA_<type>_'"` (e.g.,
  `"'NA_integer_'"`; for `NA_real_` this is `"'NA_double_'"` and for
  `NA`s in [factors](https://rdrr.io/r/base/factor.html) this is
  `"'NA_character_'"`)

- `""` is returned as `'""'`

## Notes

[names](https://rdrr.io/r/base/names.html) and
[dimnames](https://rdrr.io/r/base/dimnames.html) of `x` are dropped,
with a [warning](https://rdrr.io/r/base/warning.html) suggesting to use
[`progutils::vect_to_char(x)`](https://jessealderliesten.github.io/progutils/reference/vect_to_char.html)
to preserve names. Use [`unname()`](https://rdrr.io/r/base/unname.html)
on named `x` to prevent such warnings.

## See also

[`Quotes`](https://rdrr.io/r/base/Quotes.html) and
[`sQuote()`](https://rdrr.io/r/base/sQuote.html) for documentation on
quotes; [`toString()`](https://rdrr.io/r/base/toString.html) which is
shorthand for `paste(x, collapse = ", ")`;
[`paste0()`](https://rdrr.io/r/base/paste.html);
[`progutils::unpaste_unquote()`](https://jessealderliesten.github.io/progutils/reference/unpaste_unquote)
for the approximate opposite of `paste_quoted()`;
[`progutils::vect_to_char(x)`](https://jessealderliesten.github.io/progutils/reference/vect_to_char.html)
to preserve names and round values of numeric `x`

## Examples

``` r
paste_quoted(c(3, 4)) # "'3', '4'"
#> [1] "'3', '4'"

# Handling of special values
paste_quoted(NULL) # "'NULL'"
#> [1] "'NULL'"
paste_quoted(NA_character_) # "'NA_character_'"
#> [1] "'NA_character_'"
paste_quoted(NA_real_) # "'NA_double_'"
#> [1] "'NA_double_'"
paste_quoted(numeric(0)) # "'double(0)'"
#> [1] "'double(0)'"

# Warns about dropping names:
paste_quoted(c(a = 3, b = 4)) # "'3', '4'"
#> Warning: 'x' has names, these will be discarded. Use progutils::vect_to_char(x)
#> instead of paste_quoted(x) to preserve names of 'x'.
#> [1] "'3', '4'"

# separate '3' and '4' by a newline:
paste_quoted(c(3, 4), collapse = "\n") # "'3'\n'4'"
#> [1] "'3'\n'4'"

# data frames and matrices in 'x' lead to warnings about discarding
# dimnames and using as.vector(x, mode = "character")
x_df <- data.frame(a = c(3.14, 6.28), b = 1:2)
paste_quoted(x_df) # "'c(3.14, 6.28)', '1:2'"
#> Warning: 'x' has dimnames, these will be discarded.
#> Warning: Used as.vector(x, mode = "character") to convert 'x' of type list to a vector
#> [1] "'c(3.14, 6.28)', '1:2'"
paste_quoted(as.matrix(x_df)) # "'3.14', '6.28', '1', '2'"
#> Warning: 'x' has dimnames, these will be discarded.
#> Warning: Used as.vector(x, mode = "character") to convert 'x' of type double to a vector
#> [1] "'3.14', '6.28', '1', '2'"
```
