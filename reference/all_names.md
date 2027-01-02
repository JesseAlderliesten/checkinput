# Check that x Contains Unique, Syntactically Valid, Unadjusted Names

Check that `x` is a character vector with unique, syntactically valid
names that do **not** suggest they were adjusted or automatically
created.

## Usage

``` r
all_names(x, arg = "x", call = match.call())
```

## Arguments

- x:

  object to check.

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

### Character

`x` should be a [character
vector](https://rdrr.io/r/base/character.html): otherwise the names are
not syntactically valid.

### Unique names

The names in `x` should be unique (see
[`make.unique()`](https://rdrr.io/r/base/make.unique.html)): R functions
are not guaranteed to handle non-unique names correctly. For example,
not all operations on [data
frames](https://rdrr.io/r/base/data.frame.html) will preserve duplicated
column names.

### Syntactically valid names

The names in `x` should be [syntactically
valid](https://rdrr.io/r/base/make.names.html): operations involving
syntactically invalid names might, by definition, give undocumented
results.

Syntactically valid names only consist of letters, numbers, dots and
underscores; start with a letter, or with a dot not followed by a
number; and are **not** [reserved](https://rdrr.io/r/base/Reserved.html)
words such as [`for`](https://rdrr.io/r/base/Control.html),
[`NA`](https://rdrr.io/r/base/NA.html), only dots, or two dots followed
by a number (the latter two are **not** adjusted by
[`make.names()`](https://rdrr.io/r/base/make.names.html)). The
definition of **letter** depends on the used
[locale](https://rdrr.io/r/base/locales.html), such that accented
letters like `é` and letters like the German Eszett, that is only
present in some alphabets, are allowed by `all_names()` if they are
encoded in the used locale. See the 'Programming Notes' on a stricter
check that would **not** allow these characters to make a
locale-independent check.

### Unsuspicious names

Names in `x` should not be suspicious: suspicious names might have
arisen from names have silently been adjusted, for example when data was
read into R.

A suspicious name is a syntactically valid name that contains a pattern
suggesting it originally was not unique or not syntactically valid and
has been **adjusted** into a
[unique](https://rdrr.io/r/base/make.unique.html) syntactically valid
name.

`all_names()` **tries** to recognise suspicious names that have been
adjusted by [`make.names()`](https://rdrr.io/r/base/make.names.html),
which is used by
[`data.frame()`](https://rdrr.io/r/base/data.frame.html),
[`utils::read.csv()`](https://rdrr.io/r/utils/read.table.html), and
`data.table::fread(x, header = TRUE, check.names = TRUE)`; and
suspicious names that have been adjusted by made by
`vctrs::vec_as_names(x, repair = "universal")` which is used throughout
the [tidyverse](https://tidyverse.org/). Recognition of suspicious names
is partly based on the assumption that names originally did not contain
any dots, see the first item in the list below.

- adjustments to replace invalid characters (i.e., characters that are
  not a letter, number, dot or underscore):

  - [`make.names()`](https://rdrr.io/r/base/make.names.html) and
    `vctrs::vec_as_names(x, repair = "universal")` replace such
    characters with a dot. Their identification by `all_names()` is
    based on the assumption that names originally did **not** contain
    any dots, which is good practice preventing names containing a dot
    from being confused with
    [methods](https://rdrr.io/r/base/UseMethod.html) used on [classed
    objects](https://rdrr.io/r/base/is.object.html), even though that
    practice is not strictly followed in base R, e.g., as shown by the
    function name
    [`data.frame()`](https://rdrr.io/r/base/data.frame.html).

- adjustments to make duplicated names unique:

  - `make.names(x, unique = TRUE)` appends a dot followed by a number
    but does **not** adjust the first member of a duplicate:  
    `make.names(c("a", "b", "c", "b", "a"), unique = TRUE)` returns  
    `c("a", "b", "c", "b.1", "a.1")`

  - `vctrs::vec_as_names(x, repair = "universal")` appends three dots
    followed by a number and **does** adjust the first member of a
    duplicate:  
    `vctrs::vec_as_names(c("a", "b", "c", "b", "a"), repair = "universal")`
    returns  
    `c("a...1", "b...2", "c", "b...4", "a...5")`, with the added number
    indicating the position in the vector

- adjustments to make [reserved](https://rdrr.io/r/base/Reserved.html)
  words valid:

  - [`make.names()`](https://rdrr.io/r/base/make.names.html) appends a
    dot

  - `vctrs::vec_as_names(x, repair = "universal")` prepends a dot

- adjustments to make names that did not start with a letter, nor with a
  dot not followed by a number, syntactically valid:

  - [`make.names()`](https://rdrr.io/r/base/make.names.html) prepends
    `X`

  - `vctrs::vec_as_names(x, repair = "universal")` prepends one or more
    dots

- adjustments to name unnamed columns:

  - [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) and
    `read.csv(..., header = FALSE)` use pattern `V1`, `V2`, `V3`

  - `read.csv(..., header = TRUE)` uses pattern `X`, `X.1`, `X.2`

  - [`data.frame()`](https://rdrr.io/r/base/data.frame.html) creates
    names in a complex way, see the section 'Value' in
    [`data.frame()`](https://rdrr.io/r/base/data.frame.html) for some
    details. `all_names()` only detects names created for unnamed
    columns if the names were syntactically invalid and therefore got
    `X` put in front of them.

  It is **not** required that a complete sequence of suspicious names is
  present, e.g., `V3` will be flagged as suspicious even if `V1` and
  `V2` are absent.

## Programming Notes

### Regular expressions

The [regular expressions](https://rdrr.io/r/base/regex.html) used to
identify suspicious names are created using the following elements:

- `^` and `$` to require a pattern to start at the beginning of a string
  or reach the end of a string, respectively

- `*` or `+` to indicate the preceding symbol should be present zero or
  more times, or one or more times, respectively

- specify characters that should be present: a dot (`[.]`, `\\.` or, if
  `fixed` is `TRUE`, `.`), any digit (`[0-9]`), digits one to nine
  (`[1-9]`), characters `V` or `X`

For example, a check that `x` contains only letters, numbers, dots and
underscores could be written as
`grepl(pattern = "^[[:alnum:]._]+$", x = x)`.

Multiple patterns can be combined using `|`, the normal operator
indicating [logical OR](https://rdrr.io/r/base/Logic.html).

### Locales

A conservative check for names that are [syntactically
valid](https://rdrr.io/r/base/make.names.html) on all locales would
[only
allow](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap03.html#tag_03_265)
unaccented letters from the [basic Latin
alphabet](https://en.wikipedia.org/wiki/ISO_basic_Latin_alphabet),
digits, dots and underscores. Implementations of such a conservative
check should use a literal string like
`[0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz._]`
instead of named character classes like `[:alnum:]._` or `[0-9A-Za-z._]`
that also depend on the locale, see the section 'Extended Regular
Expressions' in [regex](https://rdrr.io/r/base/regex.html).

See [Encoding](https://rdrr.io/r/base/Encoding.html),
[locales](https://rdrr.io/r/base/locales.html),
[`validUTF8()`](https://rdrr.io/r/base/validUTF8.html), section
'Details' of
[`help("Comparison")`](https://rdrr.io/r/base/Comparison.html), section
[Locales](https://cran.r-project.org/doc/manuals/r-release/R-admin.html#Locales)
in the 'R Installation and Administration manual', and the Wikipedia
articles about [ASCII](https://en.wikipedia.org/wiki/ASCII) and
[UTF-8](https://en.wikipedia.org/wiki/UTF-8) for background on encodings
and character sets; and [regex](https://rdrr.io/r/base/regex.html) about
regular expressions.

See [`iconv()`](https://rdrr.io/r/base/iconv.html) on conversions
between encodings; package
[**stringi**](https://CRAN.R-project.org/package=stringi) for facilities
to process character strings;
[`tools::showNonASCII()`](https://rdrr.io/r/tools/showNonASCII.html) to
show non-ASCII bytes; and
[`janitor::make_clean_names()`](https://sfirke.github.io/janitor/reference/make_clean_names.html)
to transliterate non-ASCII characters.

## See also

Section 'Details' of
[`make.names()`](https://rdrr.io/r/base/make.names.html), section 'Names
and Identifiers' of [`Quotes()`](https://rdrr.io/r/base/Quotes.html),
and the [R FAQ about valid
names](https://CRAN.R-project.org/doc/manuals/R-FAQ.html#What-are-valid-names_003f)
on the syntactical validity of names.

[Reserved](https://rdrr.io/r/base/Reserved.html) for the reserved words
in R that are not allowed as names.

[`names()`](https://rdrr.io/r/base/names.html) to get or set object
names; [`make.unique()`](https://rdrr.io/r/base/make.unique.html) to
make unique names;
[`janitor::make_clean_names()`](https://sfirke.github.io/janitor/reference/make_clean_names.html)
to adjust names;
[`rlang::names_inform_repair()`](https://rlang.r-lib.org/reference/names_inform_repair.html)
for a method to report name changes if old and new names are provided.

Other collections of checks on content:
[`is_natural()`](https://jessealderliesten.github.io/checkinput/reference/is_natural.md),
[`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md),
[`is_path()`](https://jessealderliesten.github.io/checkinput/reference/is_path.md)

## Examples

``` r
valid_names <- c("a", "b2a")
all_names(x = valid_names) # TRUE
#> [1] TRUE
all_names(x = c(valid_names, valid_names[1L])) # FALSE: names occur more than once
#> Warning: Input 'c("a", "b2a", "a")' to argument 'x' contains names that occur more than once: 'a'.
#> Use 'make.names(c(valid_names, valid_names[1L]), unique = TRUE)' to create unique, syntactically valid names.
#> This invalid input occurred in the call 'all_names(x = c(valid_names, valid_names[1L]))'
#> [1] FALSE

# The character '#' makes names syntactically invalid,
# '""' is an empty name, 'for' is a reserved word.
invalid_names <- c("a", "ab#cd", "", "for")
all_names(x = invalid_names) # FALSE: syntactically invalid names
#> Warning: Input 'c("a", "ab#cd", "", "for")' to argument 'x' contains syntactically invalid names: 'ab#cd', '""', 'for'.
#> Use 'invalid_names <- make.names(invalid_names, unique = TRUE)' to create unique, syntactically valid names.
#> This invalid input occurred in the call 'all_names(x = invalid_names)'
#> [1] FALSE

# Names that have been made valid are suspicious
all_names(x = make.names(invalid_names))
#> Warning: Input 'c("a", "ab.cd", "X", "for.")' to argument 'x' contains suspicious names: 'ab.cd', 'X', 'for.'.
#> This invalid input occurred in the call 'all_names(x = make.names(invalid_names))'
#> [1] FALSE

# make.names() does not adjust names like '".."' or '"..23"' that
# are syntactically invalid because they are reserved words:
invalid_names_p2 <- c("..", "..23")
all_names(x = invalid_names_p2) # FALSE: syntactically invalid names
#> Warning: Input 'c("..", "..23")' to argument 'x' contains syntactically invalid names: '..', '..23'.
#> This invalid input occurred in the call 'all_names(x = invalid_names_p2)'
#> [1] FALSE
make.names(invalid_names_p2) # input is returned unchanged
#> [1] ".."   "..23"

# Suspicious names generate FALSE:
all_names(x = c("e.2", "a.1b", ".TRUE", "..22c", "a...2",
                "V3", "X.2", "X0...11", "X0.3", "X3"))
#> Warning: Input 'c("e.2", "a.1b", ".TRUE", "..22c", "a...2", "V3", "X.2", "X0...11", "X0.3", "X3")' to argument 'x' contains suspicious names: 'e.2', 'a.1b', '.TRUE', '..22c', 'a...2', 'V3', 'X.2', 'X0...11', 'X0.3', 'X3'.
#> This invalid input occurred in the call 'all_names(x = c("e.2", "a.1b", ".TRUE", "..22c", "a...2", "V3", "X.2", "X0...11", "X0.3", "X3"))'
#> [1] FALSE

all_names(x = "abc_def") # TRUE: 'all_names()' allows underscores
#> [1] TRUE

# names() on an object without names returns 'NULL':
all_names(x = names(1:3)) # FALSE: type 'NULL' instead of 'character'
#> Warning: Input 'NULL' to argument 'x' has type 'NULL' instead of 'character'.
#> This invalid input occurred in the call 'all_names(x = names(1:3))'
#> [1] FALSE

all_names(13) # FALSE: 'x' has type 'double' instead of 'character'
#> Warning: Input '13' to argument 'x' is numeric with type 'double' instead of 'character'.
#> This invalid input occurred in the call 'all_names(x = 13)'
#> [1] FALSE
```
