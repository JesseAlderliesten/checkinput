#### Preparations ####
expect_warning(
  expect_identical(-1L * .Machine$integer.max - 1L, NA_integer_),
  pattern = "NAs produced by integer overflow", strict = TRUE, fixed = TRUE)
expect_warning(
  expect_identical(.Machine$integer.max + 1L, NA_integer_),
  pattern = "NAs produced by integer overflow", strict = TRUE, fixed = TRUE)

# 'larger_than_tol' and 'smaller_than_tol_large' should be large enough to not
# vanish when added to 'x_large_double_pos'. To make that possible, 'tol_large'
# is used instead of the default '.Machine$double.eps^0.5'.
tol <- .Machine$double.eps^0.5
larger_than_tol <- 100 * tol
tol_large <- .Machine$double.eps^0.25
smaller_than_tol_large <- 0.01 * tol_large

x_large_double_pos <- .Machine$integer.max + 1
expect_false(is.na(x_large_double_pos))
expect_true(is.finite(x_large_double_pos))
expect_identical(sign(x_large_double_pos), 1)
expect_true(abs(x_large_double_pos + larger_than_tol - x_large_double_pos) > 0)
expect_true(
  abs(x_large_double_pos + smaller_than_tol_large - x_large_double_pos) > 0)

x_large_double_neg <- -1L * .Machine$integer.max - 1
expect_false(is.na(x_large_double_neg))
expect_true(is.finite(x_large_double_neg))
expect_identical(sign(x_large_double_neg), -1)
expect_true(abs(x_large_double_neg + larger_than_tol - x_large_double_neg) > 0)
expect_true(
  abs(x_large_double_neg + smaller_than_tol_large - x_large_double_neg) > 0)

warn_character <- "has type 'character' instead of 'numeric'"
warn_coercion <- "NAs introduced by coercion to integer range"
warn_differ <- "contains values that differ too much from the natural numbers"
warn_length <- "has length '2' instead of '1'"
warn_length_4 <- "has length '4' instead of '1'"
warn_nonpositive <- "contains non-positive numbers"
warn_smaller <- paste0("contains values that are smaller than '0.5' while",
                       " 'include_zero' is 'FALSE',\nor values that are larger",
                       " than '.Machine$integer.max'")
warn_NA <- "contains 'NA' while 'allow_NA' is 'FALSE'"
warn_NaN <- "contains 'NaN' while 'allow_NaN' is 'FALSE'"
warn_negative <- paste0("contains values that are smaller than '0',\nor",
                        " values that are larger than '.Machine$integer.max'")
warn_NULL <- "has type 'NULL' instead of 'numeric'"
warn_zerolength <- "has length '0' while 'allow_zerolength' is 'FALSE'"


#### Test the examples ####
x <- sqrt(3)^2
expect_false(x == 3)
expect_equal(x - 3, -4.44e-16)
expect_true(is_natural(x, warn = TRUE))
expect_identical(seq_len(x), 1:2)
expect_identical(seq_len(make_natural(x)), 1:3)
expect_true(is_natural(5 + 1e-9, tol = 1e-8, warn = TRUE))

expect_warning(
  expect_false(is_natural(5 + 1e-7, tol = 1e-8, warn = TRUE)),
  pattern = warn_differ, fixed = TRUE, strict = TRUE)
expect_warning(
  expect_false(is_natural(1:2, warn = TRUE)),
  pattern = warn_length, fixed = TRUE, strict = TRUE)
expect_true(all_natural(1:2, warn = TRUE))
expect_warning(
  expect_false(is_natural("a", warn = TRUE)),
  pattern = warn_character, fixed = TRUE, strict = TRUE)

expect_warning(
  expect_false(is_natural(1e-9, include_zero = FALSE, warn = TRUE)),
  pattern = warn_smaller, fixed = TRUE, strict = TRUE)
expect_true(is_natural(1e-9, include_zero = TRUE, warn = TRUE))
expect_warning(
  expect_false(is_natural(-1e-9, include_zero = TRUE, warn = TRUE)),
  pattern = warn_negative, fixed = TRUE, strict = TRUE)

expect_warning(
  expect_false(is_natural(integer(0), allow_zerolength = FALSE, warn = TRUE)),
  pattern = warn_zerolength, fixed = TRUE, strict = TRUE)
expect_true(is_natural(integer(0), allow_zerolength = TRUE, warn = TRUE))
expect_warning(
  expect_false(is_natural(numeric(0), allow_zerolength = FALSE, warn = TRUE)),
  pattern = warn_zerolength, fixed = TRUE, strict = TRUE)
expect_true(is_natural(numeric(0), allow_zerolength = TRUE, warn = TRUE))
expect_warning(
  expect_false(is_natural(logical(0), allow_zerolength = TRUE, warn = TRUE)),
  pattern = "has type 'logical' instead of 'numeric'",
  fixed = TRUE, strict = TRUE)
expect_warning(
  expect_false(is_natural(NULL, allow_zerolength = TRUE, warn = TRUE)),
  pattern = warn_NULL, fixed = TRUE, strict = TRUE)

expect_warning(
  expect_false(all_natural(data.frame(1:3), warn = TRUE)),
  pattern = "has type 'list' instead of 'numeric'",
  fixed = TRUE, strict = TRUE)
expect_warning(
  expect_false(all_natural(matrix(1:3), warn = TRUE)),
  pattern = "has dimensions (3, 1) instead of 'NULL'",
  fixed = TRUE, strict = TRUE)

expect_identical(make_natural(5 + 1e-9), 5L)
expect_warning(
  expect_error(make_natural(x = 5 + 1e-7),
               pattern = "checkinput::is_natural(5 + 1e-07)", fixed = TRUE),
  pattern = warn_differ, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(make_natural(x = c(3, 5 + 1e-9), all = FALSE),
               pattern = "checkinput::is_natural(c(3, 5 + 1e-09))",
               fixed = TRUE),
  pattern = warn_length, strict = TRUE, fixed = TRUE)
expect_identical(make_natural(x = c(3, 5 + 1e-9), all = TRUE),
                 c(3L, 5L))

expect_warning(
  expect_false(is_natural(x = x_large_double_pos, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = c(4, x_large_double_pos), all = TRUE),
    pattern = "checkinput::all_natural(c(4, x_large_double_pos))", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_natural(Inf, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = Inf),
    pattern = "checkinput::is_natural(Inf) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)


#### Tests ####

##### vector input #####
expect_warning(
  expect_false(is_natural(c(3, 5 + 1e-9, 5.0, 1.2e4), warn = TRUE)),
  pattern = warn_length_4, strict = TRUE, fixed = TRUE)
expect_true(all_natural(c(3, 5 + 1e-9, 5.0, 1.2e4), warn = TRUE))
expect_warning(
  expect_error(
    make_natural(x = c(3, 5 + 1e-9, 5.0, 1.2e4), all = FALSE),
    pattern = "is_natural(c(3, 5 + 1e-09, 5, 12000)) is not TRUE", fixed = TRUE),
  pattern = warn_length_4, strict = TRUE, fixed = TRUE)
expect_identical(
  make_natural(x = c(3, 5 + 1e-9, 5.0, 1.2e4), all = TRUE),
                 c(3L, 5L, 5L, 12000L))

##### negative numbers #####
expect_warning(
  expect_false(is_natural(-3L, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(-3L, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = -3L, all = FALSE),
    pattern = "is_natural(-3L) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = -3L, all = TRUE),
    pattern = "all_natural(-3L) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)

##### (almost) zero #####
expect_warning(
  expect_false(is_natural(0L, include_zero = FALSE, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(0L, include_zero = FALSE, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 0L, include_zero = FALSE, all = FALSE),
    pattern = "is_natural(0L) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 0L, include_zero = FALSE, all = TRUE),
    pattern = "all_natural(0L) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)

expect_true(is_natural(0L, include_zero = TRUE, warn = TRUE))
expect_true(all_natural(0L, include_zero = TRUE, warn = TRUE))
expect_identical(
  make_natural(x = 0L, include_zero = TRUE, all = FALSE), 0L)
expect_identical(
  make_natural(x = 0L, include_zero = TRUE, all = TRUE), 0L)

expect_warning(
  expect_false(is_natural(0, include_zero = FALSE, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(0, include_zero = FALSE, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 0, include_zero = FALSE, all = FALSE),
    pattern = "is_natural(0) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 0, include_zero = FALSE, all = TRUE),
    pattern = "all_natural(0) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)

expect_true(is_natural(0, include_zero = TRUE, warn = TRUE))
expect_true(all_natural(0, include_zero = TRUE, warn = TRUE))
expect_identical(
  make_natural(x = 0, include_zero = TRUE, all = FALSE), 0L)
expect_identical(
  make_natural(x = 0, include_zero = TRUE, all = TRUE), 0L)
expect_warning(
  expect_false(is_natural(1e-9, include_zero = FALSE, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(1e-9, include_zero = FALSE, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = 1e-9, include_zero = FALSE, all = FALSE),
    pattern = "is_natural(1e-09) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 1e-9, include_zero = FALSE, all = TRUE),
    pattern = "all_natural(1e-09) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)

expect_true(is_natural(1e-9, include_zero = TRUE, warn = TRUE))
expect_true(all_natural(1e-9, include_zero = TRUE, warn = TRUE))
expect_identical(
  make_natural(x = 1e-9, include_zero = TRUE, all = FALSE), 0L)
expect_identical(
  make_natural(x = 1e-9, include_zero = TRUE, all = TRUE), 0L)

expect_warning(
  expect_false(is_natural(-1e-9, include_zero = FALSE, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(-1e-9, include_zero = FALSE, warn = TRUE)),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = -1e-9, include_zero = FALSE, all = FALSE),
    pattern = "is_natural(-1e-09) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = -1e-9, include_zero = FALSE, all = TRUE),
    pattern = "all_natural(-1e-09) is not TRUE", fixed = TRUE),
  pattern = warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_natural(-1e-9, include_zero = TRUE, warn = TRUE)),
  pattern = warn_negative, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(-1e-9, include_zero = TRUE, warn = TRUE)),
  pattern = warn_negative, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = -1e-9, include_zero = TRUE, all = FALSE),
    pattern = "is_natural(-1e-09) is not TRUE", fixed = TRUE),
  pattern = warn_negative, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = -1e-9, include_zero = TRUE, all = TRUE),
    pattern = "all_natural(-1e-09) is not TRUE", fixed = TRUE),
  pattern = warn_negative, strict = TRUE, fixed = TRUE)

##### zero-length #####
for(x in list(integer(0), numeric(0))) {
  expect_warning(
    expect_false(is_natural(x, allow_zerolength = FALSE, warn = TRUE)),
    pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(all_natural(x, allow_zerolength = FALSE, warn = TRUE)),
    pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
}

for(x in list(integer(0), numeric(0))) {
  expect_true(is_natural(x, allow_zerolength = TRUE, warn = TRUE))
  expect_true(all_natural(x, allow_zerolength = TRUE, warn = TRUE))
}

for(allow_zerolength in c(TRUE, FALSE)) {
  expect_warning(
    expect_false(
      is_natural(logical(0), allow_zerolength = allow_zerolength, warn = TRUE)),
    pattern = "has type 'logical' instead of 'numeric'",
    strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(
      all_natural(logical(0), allow_zerolength = allow_zerolength, warn = TRUE)),
    pattern = "has type 'logical' instead of 'numeric'",
    strict = TRUE, fixed = TRUE)
}

expect_warning(
  expect_false(is_natural(NULL, allow_zerolength = FALSE, warn = TRUE)),
  pattern = warn_NULL, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(NULL, allow_zerolength = FALSE, warn = TRUE)),
  pattern = warn_NULL, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_natural(NULL, allow_zerolength = TRUE, warn = TRUE)),
  pattern = warn_NULL, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(NULL, allow_zerolength = TRUE, warn = TRUE)),
  pattern = warn_NULL, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = integer(0), allow_zerolength = FALSE, all = FALSE),
    pattern = "is_natural(integer(0)) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = integer(0), allow_zerolength = FALSE, all = TRUE),
    pattern = "all_natural(integer(0)) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
expect_identical(
  make_natural(x = integer(0), allow_zerolength = TRUE, all = FALSE),
  integer(0))
expect_identical(
  make_natural(x = integer(0), allow_zerolength = TRUE, all = TRUE),
  integer(0))
expect_warning(
  expect_error(
    make_natural(x = numeric(0), allow_zerolength = FALSE, all = FALSE),
    pattern = "is_natural(numeric(0)) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = numeric(0), allow_zerolength = FALSE, all = TRUE),
    pattern = "all_natural(numeric(0)) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
expect_identical(
  make_natural(x = numeric(0), allow_zerolength = TRUE, all = FALSE),
  integer(0)
)
expect_identical(
  make_natural(x = numeric(0), allow_zerolength = TRUE, all = TRUE),
  integer(0)
)

expect_warning(
  expect_error(
    make_natural(x = NULL, allow_zerolength = FALSE, all = FALSE),
    pattern = "is_natural(NULL) is not TRUE", fixed = TRUE),
  pattern = warn_NULL, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = NULL, allow_zerolength = FALSE, all = TRUE),
    pattern = "all_natural(NULL) is not TRUE", fixed = TRUE),
  pattern = warn_NULL, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = NULL, allow_zerolength = TRUE, all = FALSE),
    pattern = "is_natural(NULL) is not TRUE", fixed = TRUE),
  pattern = warn_NULL, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = NULL, allow_zerolength = TRUE, all = TRUE),
    pattern = "all_natural(NULL) is not TRUE", fixed = TRUE),
  pattern = warn_NULL, strict = TRUE, fixed = TRUE)

##### NAs and NaN #####
# Only NA_integer_ and NA_real_ are allowed if 'allow_NA' is TRUE
expect_true(
  is_natural(NA_integer_, allow_NA = TRUE, allow_NaN = FALSE, warn = TRUE))
expect_true(
  all_natural(NA_integer_, allow_NA = TRUE, allow_NaN = FALSE, warn = TRUE))
expect_identical(
  make_natural(x = NA_integer_, allow_NA = TRUE, allow_NaN = FALSE, all = FALSE),
  NA_integer_
)
expect_identical(
  make_natural(x = NA_integer_, allow_NA = TRUE, allow_NaN = FALSE, all = TRUE),
  NA_integer_
)

expect_warning(
  expect_false(
    is_natural(NA_integer_, allow_NA = FALSE, allow_NaN = TRUE, warn = TRUE)),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    all_natural(NA_integer_, allow_NA = FALSE, allow_NaN = TRUE, warn = TRUE)),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = NA_integer_, allow_NA = FALSE, allow_NaN = TRUE,
                 all = FALSE),
    pattern = "is_natural(NA_integer_) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = NA_integer_, allow_NA = FALSE, allow_NaN = TRUE,
                 all = TRUE),
    pattern = "all_natural(NA_integer_) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)

expect_true(is_natural(NA_real_, allow_NA = TRUE, allow_NaN = FALSE, warn = TRUE))
expect_true(all_natural(NA_real_, allow_NA = TRUE, allow_NaN = FALSE, warn = TRUE))
expect_silent(
  expect_identical(
    make_natural(x = NA_real_, allow_NA = TRUE, allow_NaN = FALSE, all = FALSE),
    NA_integer_
  )
)
expect_silent(
  expect_identical(
    make_natural(x = NA_real_, allow_NA = TRUE, allow_NaN = FALSE, all = TRUE),
    NA_integer_
  )
)

expect_warning(
  expect_false(is_natural(NA_real_, allow_NA = FALSE, allow_NaN = TRUE, warn = TRUE)),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(NA_real_, allow_NA = FALSE, allow_NaN = TRUE, warn = TRUE)),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = NA_real_, allow_NA = FALSE, allow_NaN = TRUE, all = FALSE),
    pattern = "is_natural(NA_real_) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = NA_real_, allow_NA = FALSE, allow_NaN = TRUE, all = TRUE),
    pattern = "all_natural(NA_real_) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)

expect_true(is_natural(NaN, allow_NA = FALSE, allow_NaN = TRUE, warn = TRUE))
expect_true(all_natural(NaN, allow_NA = FALSE, allow_NaN = TRUE, warn = TRUE))
expect_identical(make_natural(NaN, allow_NA = FALSE, allow_NaN = TRUE), NA_integer_)

expect_warning(
  expect_false(is_natural(NaN, allow_NA = TRUE, allow_NaN = FALSE, warn = TRUE)),
  pattern = warn_NaN, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(NaN, allow_NA = TRUE, allow_NaN = FALSE, warn = TRUE)),
  pattern = warn_NaN, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(NaN, allow_NA = TRUE, allow_NaN = FALSE),
    pattern = "checkinput::is_natural(NaN) is not TRUE", fixed = TRUE),
  pattern = warn_NaN, strict = TRUE, fixed = TRUE)

for(allow_NaN in c(FALSE, TRUE)) {
  for(allow_NA in c(FALSE, TRUE)) {
    for(x in list(NA, NA_complex_, NA_character_)) {
      expect_warning(
        expect_false(
          is_natural(x, allow_NA = allow_NA, allow_NaN = allow_NaN, warn = TRUE)),
        pattern = "instead of 'numeric'", strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(
          all_natural(x, allow_NA = allow_NA, allow_NaN = allow_NaN, warn = TRUE)),
        pattern = "instead of 'numeric'", strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_error(
          make_natural(x = x, allow_NA = allow_NA, allow_NaN = allow_NaN,
                       all = FALSE),
          pattern = "is_natural(x) is not TRUE", fixed = TRUE),
        pattern = "instead of 'numeric'", strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_error(
          make_natural(x = x, allow_NA = allow_NA, allow_NaN = allow_NaN,
                       all = TRUE),
          pattern = "all_natural(x) is not TRUE", fixed = TRUE),
        pattern = "instead of 'numeric'", strict = TRUE, fixed = TRUE)
    }
  }
}

for(allow_NA in c(FALSE, TRUE)) {
  expect_warning(
    expect_false(
      is_natural(x = NaN, allow_NA = allow_NA, allow_NaN = FALSE, warn = TRUE)),
    pattern = warn_NaN, strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(
      all_natural(x = NaN, allow_NA = allow_NA, allow_NaN = FALSE, warn = TRUE)),
    pattern = warn_NaN, strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_error(
      make_natural(x = NaN, allow_NA = allow_NA, allow_NaN = FALSE, all = FALSE),
      pattern = "is_natural(NaN) is not TRUE", fixed = TRUE),
    pattern = warn_NaN, strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_error(
      make_natural(x = NaN, allow_NA = allow_NA, allow_NaN = FALSE, all = TRUE),
      pattern = "all_natural(NaN) is not TRUE", fixed = TRUE),
    pattern = warn_NaN, strict = TRUE, fixed = TRUE)
}

##### large values and Inf #####

# Testing values that cannot be represented as integer by R
expect_warning(
  expect_false(is_natural(x_large_double_pos, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(x_large_double_pos, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = x_large_double_pos, all = FALSE),
    pattern = "checkinput::is_natural(x_large_double_pos)", fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_pos, all = TRUE),
    pattern = "checkinput::all_natural(x_large_double_pos)", fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(
    is_natural(x_large_double_pos - smaller_than_tol_large, tol = tol_large,
               warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    all_natural(x_large_double_pos - smaller_than_tol_large, tol = tol_large,
                warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = x_large_double_pos - smaller_than_tol_large,
                 tol = tol_large, all = FALSE),
    pattern = "checkinput::is_natural(x_large_double_pos - smaller_than_tol_large)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_pos - smaller_than_tol_large,
                 tol = tol_large, all = TRUE),
    pattern = "checkinput::all_natural(x_large_double_pos - smaller_than_tol_large)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(
    is_natural(x_large_double_pos + smaller_than_tol_large, tol = tol_large,
               warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    all_natural(x_large_double_pos + smaller_than_tol_large, tol = tol_large,
                warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = x_large_double_pos + smaller_than_tol_large,
                 tol = tol_large, all = FALSE),
    pattern = "checkinput::is_natural(x_large_double_pos + smaller_than_tol_large)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_pos + smaller_than_tol_large,
                 tol = tol_large, all = TRUE),
    pattern = "checkinput::all_natural(x_large_double_pos + smaller_than_tol_large)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(
    is_natural(x_large_double_pos - larger_than_tol, tol = tol, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    all_natural(x_large_double_pos - larger_than_tol, tol = tol, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = x_large_double_pos - larger_than_tol, tol = tol, all = FALSE),
    pattern = "checkinput::is_natural(x_large_double_pos - larger_than_tol)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_pos - larger_than_tol, tol = tol, all = TRUE),
    pattern = "checkinput::all_natural(x_large_double_pos - larger_than_tol)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(
    is_natural(x_large_double_pos + larger_than_tol, tol = tol, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    all_natural(x_large_double_pos + larger_than_tol, tol = tol, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_pos + larger_than_tol, tol = tol,
                 all = FALSE),
    pattern = "checkinput::is_natural(x_large_double_pos + larger_than_tol)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_pos + larger_than_tol, tol = tol,
                 all = TRUE),
    pattern = "checkinput::all_natural(x_large_double_pos + larger_than_tol)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

# Negative numbers are not considered natural
expect_warning(
  expect_false(is_natural(x_large_double_neg, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(x_large_double_neg, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(
    is_natural(x_large_double_neg - smaller_than_tol_large, tol = tol_large,
               warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    all_natural(x_large_double_neg - smaller_than_tol_large, tol = tol_large,
                warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    is_natural(x_large_double_neg + smaller_than_tol_large, tol = tol_large,
               warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    all_natural(x_large_double_neg + smaller_than_tol_large, tol = tol_large,
                warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(
    is_natural(x_large_double_neg - larger_than_tol, tol = tol, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    all_natural(x_large_double_neg - larger_than_tol, tol = tol, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    is_natural(x_large_double_neg + larger_than_tol, tol = tol, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    all_natural(x_large_double_neg + larger_than_tol, tol = tol, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = x_large_double_neg, tol = tol, all = FALSE),
    pattern = "checkinput::is_natural(x_large_double_neg)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_neg, tol = tol, all = TRUE),
    pattern = "checkinput::all_natural(x_large_double_neg)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = x_large_double_neg - smaller_than_tol_large, tol = tol_large,
                 all = FALSE),
    pattern = "checkinput::is_natural(x_large_double_neg - smaller_than_tol_large)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_neg - smaller_than_tol_large, tol = tol_large,
                 all = TRUE),
    pattern = "checkinput::all_natural(x_large_double_neg - smaller_than_tol_large)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = x_large_double_neg + smaller_than_tol_large, tol = tol_large,
                 all = FALSE),
    pattern = "checkinput::is_natural(x_large_double_neg + smaller_than_tol_large)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_neg + smaller_than_tol_large, tol = tol_large,
                 all = TRUE),
    pattern = "checkinput::all_natural(x_large_double_neg + smaller_than_tol_large)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = x_large_double_neg - larger_than_tol, tol = tol,
                 all = FALSE),
    pattern = "checkinput::is_natural(x_large_double_neg - larger_than_tol)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_neg - larger_than_tol, tol = tol,
                 all = TRUE),
    pattern = "checkinput::all_natural(x_large_double_neg - larger_than_tol)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    make_natural(x = x_large_double_neg + larger_than_tol, tol = tol,
                 all = FALSE),
    pattern = "checkinput::is_natural(x_large_double_neg + larger_than_tol)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = x_large_double_neg + larger_than_tol, tol = tol,
                 all = TRUE),
    pattern = "checkinput::all_natural(x_large_double_neg + larger_than_tol)",
    fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_natural(Inf, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_natural(Inf, warn = TRUE)),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = Inf, tol = tol, all = FALSE),
    pattern = "checkinput::is_natural(Inf)", fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = Inf, tol = tol, all = TRUE),
    pattern = "checkinput::all_natural(Inf)", fixed = TRUE),
  warn_smaller, strict = TRUE, fixed = TRUE)

##### Miscellaneous #####
for(x in list(FALSE, TRUE, data.frame(a = "nco"),
              as.matrix(data.frame(a = "nco")))) {
  expect_warning(
    expect_false(is_natural(x, warn = TRUE)),
    pattern = "instead of 'numeric'", strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(all_natural(x, warn = TRUE)),
    pattern = "instead of 'numeric'", strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_error(
      make_natural(x = x, all = FALSE),
      pattern = "checkinput::is_natural(x)", fixed = TRUE),
    pattern = "instead of 'numeric'", strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_error(
      make_natural(x = x, all = TRUE),
      pattern = "checkinput::all_natural(x)", fixed = TRUE),
    pattern = "instead of 'numeric'", strict = TRUE, fixed = TRUE)
}

expect_silent(expect_false(is_natural(x = "a", warn = FALSE)))
expect_silent(expect_false(all_natural(x = "a", warn = FALSE)))

##### Erroneous arguments #####
expect_warning(
  expect_error(
    is_natural(3, include_zero = NA, warn = TRUE),
    pattern = "is_logical(include_zero) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_natural(c(3, 5), include_zero = NA, warn = TRUE),
    pattern = "is_logical(include_zero) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 3, include_zero = NA, all = FALSE),
    pattern = "is_logical(include_zero) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = c(3, 5), include_zero = NA, all = TRUE),
    pattern = "is_logical(include_zero) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_natural(3, allow_zerolength = NA, warn = TRUE),
    pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_natural(c(3, 5), allow_zerolength = NA, warn = TRUE),
    pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 3, allow_zerolength = NA, all = FALSE),
    pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = c(3, 5), allow_zerolength = NA, all = TRUE),
    pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_natural(3, allow_NA = NA, warn = TRUE),
    pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_natural(c(3, 5), allow_NA = NA, warn = TRUE),
    pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 3, allow_NA = NA, all = FALSE),
    pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = c(3, 5), allow_NA = NA, all = TRUE),
    pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_natural(3, tol = -3, warn = TRUE),
    pattern = "is_positive(tol) is not TRUE", fixed = TRUE),
  pattern = warn_nonpositive, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_natural(c(3, 5), tol = -3, warn = TRUE),
    pattern = "is_positive(tol) is not TRUE", fixed = TRUE),
  pattern = warn_nonpositive, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 3, all = FALSE, tol = -3),
    pattern = "is_positive(tol) is not TRUE", fixed = TRUE),
  pattern = warn_nonpositive, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = c(3, 5), all = TRUE, tol = -3),
    pattern = "is_positive(tol) is not TRUE", fixed = TRUE),
  pattern = warn_nonpositive, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_natural(3, tol = 0, warn = TRUE),
    pattern = "is_positive(tol) is not TRUE", fixed = TRUE),
  pattern = warn_nonpositive, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_natural(c(3, 5), tol = 0, warn = TRUE),
    pattern = "is_positive(tol) is not TRUE", fixed = TRUE),
  pattern = warn_nonpositive, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 3, all = FALSE, tol = 0),
    pattern = "is_positive(tol) is not TRUE", fixed = TRUE),
  pattern = warn_nonpositive, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = c(3, 5), all = TRUE, tol = 0),
    pattern = "is_positive(tol) is not TRUE", fixed = TRUE),
  pattern = warn_nonpositive, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 3, all = 0),
    pattern = "is_logical(all) is not TRUE", fixed = TRUE),
  pattern = "has type 'double' instead of 'logical'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    make_natural(x = 3, all = NA),
    pattern = "is_logical(all) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_natural(3, warn = NA),
    pattern = "is_logical(warn) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_natural(3, warn = NA),
    pattern = "is_logical(warn) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)


#### Remove objects used in tests ####
rm(allow_NA, allow_NaN, allow_zerolength, larger_than_tol,
   smaller_than_tol_large, tol, tol_large, warn_character, warn_coercion,
   warn_differ, warn_length, warn_length_4, warn_NA, warn_NaN, warn_negative,
   warn_nonpositive, warn_NULL, warn_smaller, warn_zerolength, x,
   x_large_double_neg, x_large_double_pos)
