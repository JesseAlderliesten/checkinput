# Check that x is a Zero-Length Object

Check that the length of `x` is zero, or, if `invert` is `TRUE`, that
the length of `x` is **not** zero.

## Usage

``` r
is_zerolength(x, invert = FALSE, arg = "x", call = match.call())
```

## Arguments

- x:

  object to check.

- invert:

  check that `x` is **not** a zero-length object?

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

## Notes

[Zero-length](https://rdrr.io/r/base/length.html) objects can have
different [types](https://rdrr.io/r/base/typeof.html): NULL
([`NULL`](https://rdrr.io/r/base/NULL.html)), logical (`logical(0)`),
integer (`integer(0)`), double (`numeric(0)`), complex (`complex(0)`),
character (`character(0)`), and list
([`list()`](https://rdrr.io/r/base/list.html) and
[`data.frame()`](https://rdrr.io/r/base/data.frame.html)).

`""` is **not** a zero-length object: it has a `length` of one despite
its [width](https://rdrr.io/r/base/nchar.html) of zero characters. A
[data frame](https://rdrr.io/r/base/data.frame.html) with zero rows is
**not** a zero-length object: it has `length` equal to the number of
columns. In contrast, a [matrix](https://rdrr.io/r/base/matrix.html)
with zero rows **is** a zero-length object, see the `Examples`.

[`is.null()`](https://rdrr.io/r/base/NULL.html) should be used to check
that an object is `NULL` and, more generally,
`isTRUE(all.equal(x, <zero-length object>))` should be used to check
equality to a zero-length object. Checking equality should **not** be
done by using [`==`](https://rdrr.io/r/base/Comparison.html) because
that leads to `logical(0)` if any of the sides contains a zero-length
object, which gives an error when used as complete [conditional
statement](https://rdrr.io/r/base/Control.html).

Although zero-length objects are discarded when combined into a vector
with other values, their types **are** taken into account for type
coercion, see the vignette *Type coercion*:
[`vignette("type_coercion", package = "checkinput")`](https://jessealderliesten.github.io/checkinput/articles/type_coercion.html).
For example, the numeric vector `314` will be coerced to the character
vector `"314"` when it is combined into a vector with zero-length
`character(0)`, such that `c(314, character(0))` results in the
character vector `"314"`, **not** in the numeric vector `314`.

`all(logical(0))` returns `TRUE`, see the 'Note' in
[`all()`](https://rdrr.io/r/base/all.html). This is also the case for
`all(numeric(0))` and `all(character(0))` that get coerced to type
`logical`.

## See also

Vignette *Type coercion*:
[`vignette("type_coercion", package = "checkinput")`](https://jessealderliesten.github.io/checkinput/articles/type_coercion.md).

Other collections of checks on length and dimensions:
[`has_dim()`](https://jessealderliesten.github.io/checkinput/reference/has_dim.md)

## Examples

``` r
is_zerolength(x = character(0)) # TRUE
#> [1] TRUE
is_zerolength(x = NULL) # TRUE
#> [1] TRUE
is_zerolength(x = 0) # FALSE
#> Warning: Input '0' to argument 'x' has length 1 instead of zero: '0'.
#> This invalid input occurred in the call 'is_zerolength(x = 0)'
#> [1] FALSE
is_zerolength(x = "") # FALSE
#> Warning: Input '""' to argument 'x' has length 1 instead of zero: '""'.
#> This invalid input occurred in the call 'is_zerolength(x = "")'
#> [1] FALSE

is_zerolength(x = character(0), invert = TRUE) # FALSE
#> Warning: Input 'character(0)' to argument 'x' has length 0 instead of non-zero: 'character(0)'.
#> This invalid input occurred in the call 'is_zerolength(x = character(0), invert = TRUE)'
#> [1] FALSE
is_zerolength(x = NULL, invert = TRUE) # FALSE
#> Warning: Input 'NULL' to argument 'x' has length 0 instead of non-zero: 'NULL'.
#> This invalid input occurred in the call 'is_zerolength(x = NULL, invert = TRUE)'
#> [1] FALSE
is_zerolength(x = 0, invert = TRUE) # TRUE
#> [1] TRUE
is_zerolength(x = "", invert = TRUE) # TRUE
#> [1] TRUE

df <- data.frame(a = 314)
zerorow_df <- df[numeric(0), , drop = FALSE]
# A matrix with zero rows *is* a zero-length object
is_zerolength(x = as.matrix(zerorow_df))
#> [1] TRUE
# A dataframe with zero rows is *not* a zero-length object
is_zerolength(x = zerorow_df)
#> Warning: Input 'structure(list(a = numeric(0)), row.names = integer(0), class = "data.frame")' to argument 'x' has length 1 instead of zero: ''.
#> This invalid input occurred in the call 'is_zerolength(x = zerorow_df)'
#> [1] FALSE

# Zero-length objects affect type coercion.
num <- 314
str(num) # num 314
#>  num 314
zerochar <- character(0)
str(zerochar) # chr(0)
#>  chr(0) 
str(c(num, zerochar)) # chr "314", not num 314
#>  chr "314"
```
