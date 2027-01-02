#### tests ####
expect_true(has_type(x = c(3L, 4L), type = "integer"))
expect_warning(
  expect_false(has_type(x = 3L, type = "double")),
  pattern = "is numeric with type 'integer' instead of 'double'",
  strict = TRUE, fixed = TRUE)
expect_true(has_type(x = c(3L, 4L), type = "numeric"))
expect_warning(
  expect_false(has_type(x = 3L, type = "character")),
  pattern = "is numeric with type 'integer' instead of 'character'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = 3L, factors_are_integer = FALSE, type = "factor")),
  pattern = "is numeric with type 'integer' instead of being a factor",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = 3L, factors_are_integer = TRUE, type = "factor")),
  pattern = "is numeric with type 'integer' instead of being a factor",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = 3L, type = "list")),
  pattern = "is numeric with type 'integer' instead of 'list'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(has_type(x = 3.2, type = "integer")),
  pattern = "is numeric with type 'double' instead of 'integer'",
  strict = TRUE, fixed = TRUE)
expect_true(has_type(x = c(3.2, 4.2), type = "double"))
expect_true(has_type(x = c(3.2, 4.2), type = "numeric"))
expect_warning(
  expect_false(has_type(x = 3.2, type = "character")),
  pattern = "is numeric with type 'double' instead of 'character'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = 3.2, type = "factor")),
  pattern = "is numeric with type 'double' instead of being a factor",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = 3.2, type = "list")),
  pattern = "is numeric with type 'double' instead of 'list'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(has_type(x = "nco", type = "integer")),
  pattern = "has type 'character' instead of 'integer'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = "nco", type = "double")),
  pattern = "has type 'character' instead of 'double'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = "nco", type = "numeric")),
  pattern = "has type 'character' instead of being 'numeric'",
  strict = TRUE, fixed = TRUE)
expect_true(has_type(x = c("nco", "abc"), type = "character"))
expect_warning(
  expect_false(has_type(x = "nco", type = "factor")),
  pattern = "has type 'character' instead of being a factor",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = "nco", type = "list")),
  pattern = "has type 'character' instead of 'list'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(has_type(x = factor(3L), factors_are_integer = FALSE, type = "integer")),
  pattern = "is a factor instead of having type 'integer' but not being a factor",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = factor("c"), factors_are_integer = FALSE, type = "integer")),
  pattern = "is a factor instead of having type 'integer' but not being a factor",
  strict = TRUE, fixed = TRUE)
expect_true(
  has_type(x = factor(c(3L, 4L)), factors_are_integer = TRUE, type = "integer"))
expect_true(
  has_type(x = factor(c("c", "d")), factors_are_integer = TRUE, type = "integer"))
expect_warning(
  expect_false(has_type(x = factor(3L), type = "double")),
  pattern = "is a factor instead of having type 'double'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = factor(3.2), type = "double")),
  pattern = "is a factor instead of having type 'double'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = factor(3L), type = "numeric")),
  pattern = "is a factor instead of being 'numeric'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = factor(c("c", "d")), type = "character")),
  pattern = "is a factor instead of having type 'character'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_type(x = factor(3L), type = "character")),
  pattern = "is a factor instead of having type 'character'",
  strict = TRUE, fixed = TRUE)
expect_true(has_type(x = factor(3L), type = "factor"))
expect_true(has_type(x = factor(c("c", "d")), type = "factor"))
expect_warning(
  expect_false(has_type(x = factor(3L), type = "list")),
  pattern = "is a factor instead of having type 'list'",
  strict = TRUE, fixed = TRUE)

expect_true(has_type(x = list(3L, 3.2), type = "list"))


##### invalid input #####
expect_error(
  has_type(x = 3L, type = 3L),
  pattern = "is.character(type) is not TRUE",
  fixed = TRUE)

expect_error(
  has_type(x = 3L, type = c("character", "numeric")),
  pattern = "length(type) == 1L is not TRUE",
  fixed = TRUE)

expect_error(
  has_type(x = 3L, type = NA_character_),
  pattern = "!is.na(type) is not TRUE",
  fixed = TRUE)

expect_error(
  has_type(x = 3L, type = "numeric", factors_are_integer = 1),
  pattern = "isFALSE(factors_are_integer) || isTRUE(factors_are_integer) is not TRUE",
  fixed = TRUE)

expect_error(
  has_type(x = 3L, type = "numeric", factors_are_integer = NA),
  pattern = "isFALSE(factors_are_integer) || isTRUE(factors_are_integer) is not TRUE",
  fixed = TRUE)
