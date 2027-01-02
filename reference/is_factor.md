# Check that x is a Valid Factor

Check that `x` is a valid [factor](https://rdrr.io/r/base/factor.html)
with only allowed values in its
[levels](https://rdrr.io/r/base/levels.html).

## Usage

``` r
is_factor(
  x,
  allow_empty = FALSE,
  allow_zerolength = FALSE,
  allow_NA = FALSE,
  allow_NA_vals = FALSE,
  allow_NA_unrepaired = TRUE,
  allow_unused = TRUE,
  arg = "x",
  call = match.call()
)
```

## Arguments

- x:

  object to check.

- allow_empty:

  `TRUE` or `FALSE`: allow empty strings (`""`) in the levels of `x`?

- allow_zerolength:

  `TRUE` or `FALSE`: allow
  [zero-length](https://jessealderliesten.github.io/checkinput/reference/is_zerolength.md)
  levels of `x`?

- allow_NA:

  `TRUE` or `FALSE`: allow [NA](https://rdrr.io/r/base/NA.html)s in the
  levels of `x`?

- allow_NA_vals:

  `TRUE` or `FALSE`: allow [NA](https://rdrr.io/r/base/NA.html)s in the
  values of `x`?

- allow_NA_unrepaired:

  `TRUE` or `FALSE`: allow [NA](https://rdrr.io/r/base/NA.html)s in the
  values of `x` if they are **not** in the levels of `x`?

- allow_unused:

  `TRUE` or `FALSE`: allow unused levels in `x`?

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

`x` should be a [factor](https://rdrr.io/r/base/factor.html) with
character-type [levels](https://rdrr.io/r/base/levels.html) according to
[`all_characters()`](https://jessealderliesten.github.io/checkinput/reference/all_characters.md).

[NA](https://rdrr.io/r/base/NA.html)s are allowed in the levels of `x`
if `allow_NA` is `TRUE` and in the values of `x` if `allow_NA_vals` is
`TRUE`.

If [NA](https://rdrr.io/r/base/NA.html)s are present in the levels of
`x` but not in its values, a warning is issued if `allow_NA` is `TRUE`
but `allow_unused` is `FALSE`, warning about `NA_character_` as level of
`x` not being present as value:
`is_factor(addNA(factor("a")), allow_NA = TRUE, allow_unused = FALSE)`.

If `NA`s are present in the values of `x` but not in its levels, a
warning is issued if `allow_NA_vals` is `TRUE` but `allow_NA_unrepaired`
is `FALSE`, warning about `NA_character_` as value in `x` not being
present as level:
`is_factor(factor(x = c("a", "b"), levels = "a"), allow_NA_vals = TRUE, allow_NA_unrepaired = FALSE)`.

Finally, `NA` can be present in both the levels of `x` and the values of
`x`: `addNA(factor(x = "a", levels = "b"))`. This is allowed if ...

## See also

[`addNA()`](https://rdrr.io/r/base/factor.html),
[`factor()`](https://rdrr.io/r/base/factor.html),
[`levels()`](https://rdrr.io/r/base/levels.html) used by this function

[progutils::reorder_levels()](https://jessealderliesten.github.io/progutils/reference/reorder_levels.html)
and
[progutils::replace_vals()](https://jessealderliesten.github.io/progutils/reference/replace_vals.html)
for operations on factors

Other collections of checks on type:
[`all_characters()`](https://jessealderliesten.github.io/checkinput/reference/all_characters.md),
[`has_type()`](https://jessealderliesten.github.io/checkinput/reference/has_type.md),
[`is_logical()`](https://jessealderliesten.github.io/checkinput/reference/is_logical.md),
[`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)

## Examples

``` r
char <- letters[c(1:2, 2:3)]
fact <- factor(char)
is_factor(fact) # TRUE
#> [1] TRUE
is_factor(char) # FALSE: an object of class 'character'
#> Warning: Input 'c("a", "b", "b", "c")' to argument 'x' is not a factor but an object of class 'character'.
#> This invalid input occurred in the call 'is_factor(x = char)'
#> [1] FALSE

fact_empty <- factor(c("a", "", "c"))
is_factor(fact_empty, allow_empty = TRUE) # TRUE
#> [1] TRUE
is_factor(fact_empty, allow_empty = FALSE) # FALSE: non-character levels
#> Warning: Input 'c("", "a", "c")' to argument 'x' contains empty characters while 'allow_empty' is 'FALSE'.
#> This invalid input occurred in the call 'is_factor(x = fact_empty, allow_empty = FALSE)'
#> Warning: Input 'structure(c(2L, 1L, 3L), levels = c("", "a", "c"), class = "factor")' to argument 'x' has non-character levels according to 'checkinput::all_characters(x, ...)': '""'.
#> This invalid input occurred in the call 'is_factor(x = fact_empty, allow_empty = FALSE)'
#> [1] FALSE

f1 <- factor(1:2, levels = 1L) # NA in values
f2 <- addNA(f1)                # NA in values and levels
f3 <- addNA(factor(1L))        # NA in levels

is_factor(f1)
#> Warning: Input 'structure(c(1L, NA), levels = "1", class = "factor")' to argument 'x' contains 'NA' while 'allow_NA_vals' is 'FALSE'.
#> This invalid input occurred in the call 'is_factor(x = f1)'
#> [1] FALSE
is_factor(f2)
#> Warning: Input 'c("1", NA)' to argument 'x' contains 'NA' while 'allow_NA' is 'FALSE'.
#> This invalid input occurred in the call 'is_factor(x = f2)'
#> Warning: Input 'structure(1:2, levels = c("1", NA), class = "factor")' to argument 'x' has non-character levels according to 'checkinput::all_characters(x, ...)': 'NA_character_'.
#> This invalid input occurred in the call 'is_factor(x = f2)'
#> [1] FALSE
is_factor(f3)
#> Warning: Input 'c("1", NA)' to argument 'x' contains 'NA' while 'allow_NA' is 'FALSE'.
#> This invalid input occurred in the call 'is_factor(x = f3)'
#> Warning: Input 'structure(1L, levels = c("1", NA), class = "factor")' to argument 'x' has non-character levels according to 'checkinput::all_characters(x, ...)': 'NA_character_'.
#> This invalid input occurred in the call 'is_factor(x = f3)'
#> [1] FALSE
```
