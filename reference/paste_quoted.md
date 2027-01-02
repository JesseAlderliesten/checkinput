# Quote and Concatenate to a String

Quote elements of a vector and concatenate the result to a character
string.

## Usage

``` r
paste_quoted(x)
```

## Arguments

- x:

  Object to be converted to a character string.

## Value

A character string consisting of the elements of `x` surrounded by
single quotes, separated by commas.

## Details

Empty quotes (`""`) and zero-length objects are modified to show which
kind of object is involved instead of showing empty line.

[`NA`](https://rdrr.io/r/base/NA.html)s other than
[`NaN`](https://rdrr.io/r/base/is.finite.html) are modified to show
which kind of `NA` is involved instead of showing `NA` for any type of
`NA`, except when `NA`s occur in
[factors](https://rdrr.io/r/base/factor.html) which **are** shown as
`NA`.

The handling of factors **might change** in future releases.

## See also

[`progutils::paste_quoted()`](https://jessealderliesten.github.io/progutils/reference/paste_quoted.html)
for a fuller version of this function.

Other collections of utility functions:
[`is_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
[`warn_invalid()`](https://jessealderliesten.github.io/checkinput/reference/warn_invalid.md)

## Examples

``` r
paste_quoted(c(3, 4)) # "'3', '4'"
#> [1] "'3', '4'"

# Nicer handling of special values
message(paste_quoted(NULL))       # 'NULL'
#> 'NULL'
message(NULL)                     # <empty>
#> 
message(paste_quoted(logical(0))) # 'logical(0)'
#> 'logical(0)'
message(logical(0))               # <empty>
#> 
message(paste_quoted(""))         # '""'
#> '""'
message("")                       # <empty>
#> 
message(paste_quoted(NA))         # 'NA'
#> 'NA'
message(NA)                       # 'NA'
#> NA
message(paste_quoted(NA_real_))   # 'NA_real_'
#> 'NA_real_'
message(NA_real_)                 # 'NA'
#> NA

# NAs in factors are all shown as 'NA', irrespective of their type
message(paste_quoted(as.factor(c("a", NA_character_, "a"))))
#> 'a', 'NA', 'a'
# 'a', 'NA', 'a'
message(paste_quoted(as.factor(c(1, NA_real_, 1))))
#> '1', 'NA', '1'
# '1', 'NA', '1'
message(paste_quoted(as.factor(c(TRUE, NA))))
#> 'TRUE', 'NA'
# 'TRUE', 'NA'

# Zero-length input to factors shows the complete structure:
message(paste_quoted(as.factor(logical(0))))
#> 'structure(integer(0), levels = character(0), class = "factor")'
# 'structure(integer(0), levels = character(0), class = "factor")'
# which is verbose but correct, see dput(as.factor(logical(0))).
```
