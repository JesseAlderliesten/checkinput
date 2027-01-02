# Design choices

## Introduction and notation

This vignette explains the design choices of **checkinput**. It also
shows how to get a named boolean vector indicating for each element of
`x` if it is `TRUE` or `FALSE` according to the check functions.

## Errors and warnings

The check functions of **checkinput** return either `TRUE` or `FALSE`
and do **not** throw errors for any input to `x`: throwing an error
about `x` is deferred to
[`stopifnot()`](https://rdrr.io/r/base/stopifnot.html) in which calls to
functions from **checkinput** are typically wrapped when they are used
inside other functions. However, the check functions issue a warning
when returning `FALSE`, indicating what feature of the input led them to
return `FALSE` and how that should be adjusted to make them return
`TRUE`. Set argument `warn` to `FALSE` to suppress this, e.g., when
using the check functions in if-else statements inside functions.

Errors **are** thrown about invalid input to arguments other than `x`,
e.g., when a value other than `TRUE` or `FALSE` is used for argument
`allow_NA`. In addition, the utility function `make_natural(x)` throws
an error if `x` is **not** a natural number according to `is_natural(x)`
or `all_natural(x)`.

The default arguments make functions of **checkinput** more restrictive
than the equivalent functions in base **R** because the functions of
**checkinput** are intended for argument checking. For example,
[`checkinput::is_logical()`](https://jessealderliesten.github.io/checkinput/reference/is_logical.md)
by default returns `FALSE` for `logical(0)` because zero-length `x` is
usually unwanted in function arguments, whereas
[`base::is.logical()`](https://rdrr.io/r/base/logical.html) returns
`TRUE` for `logical(0)` because it has `type` logical.

## Length of `x`

By default, the `is_*` check functions only return `TRUE` for `x` of
length one (with the obvious exception of `is_zerolength(x)`) and the
`all_*` check functions return `TRUE` for `x` of length larger than
zero. Set argument `allow_zero` to `TRUE` to let check functions also
return `TRUE` for zero-length `x` of the correct type. See
[`help("is_zerolength")`](https://jessealderliesten.github.io/checkinput/reference/is_zerolength.md)
and
[`vignette("type_coercion", package = "checkinput")`](https://jessealderliesten.github.io/checkinput/articles/type_coercion.html)
for a discussion of some issues with zero-length input.

## `NA` and `NaN` in `x`

By default, the check functions return `FALSE` for `x` containing `NA`
or `NaN`. Set argument `allow_NA` to `TRUE` to let them return `TRUE`
for `x` containing `NA` of the correct type, and set argument
`allow_NaN` in functions like
[`is_number()`](https://jessealderliesten.github.io/checkinput/reference/is_number.md)
to `TRUE` to let them return `TRUE` for `x` containing `NaN`.

## Return

The check functions of **checkinput** return either `TRUE` or `FALSE`.
To get a named boolean vector indicating for each element of `x` if it
is `TRUE` or `FALSE` according to the check functions, use
`vapply(X = x, FUN = all_<func>, FUN.VALUE = logical(1))` instead of
`all_<func>(x)`, where `all_<func>` should be replaced with the relevant
function name. For example, to check which elements of `x` are valid
names, use `vapply(X = x, FUN = all_names, FUN.VALUE = logical(1))`
instead of `all_names(x)`. Other function arguments passed to
[`all_names()`](https://jessealderliesten.github.io/checkinput/reference/all_names.md),
e.g., `allow_underscore = FALSE` to not allow underscores, should be
placed behind argument `FUN.VALUE`:
`vapply(X = x, FUN = all_names, FUN.VALUE = logical(1), allow_underscore = FALSE)`.
