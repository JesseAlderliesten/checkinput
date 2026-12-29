expect_true(.is_type(x = 3L, type = "integer"))
expect_warning(
  expect_false(.is_type(x = 3L, type = "double")),
  pattern = "is numeric with type 'integer' instead of 'double'",
  strict = TRUE, fixed = TRUE)
expect_true(.is_type(x = 3L, type = "numeric"))
expect_warning(
  expect_false(.is_type(x = 3L, type = "character")),
  pattern = "is numeric with type 'integer' instead of 'character'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(.is_type(x = 3L, factors_are_integer = FALSE, type = "factor")),
  pattern = "is numeric with type 'integer' instead of being a factor",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(.is_type(x = 3L, factors_are_integer = TRUE, type = "factor")),
  pattern = "is numeric with type 'integer' instead of being a factor",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(.is_type(x = 3L, type = "list")),
  pattern = "is numeric with type 'integer' instead of 'list'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(.is_type(x = 3.2, type = "integer")),
  pattern = "is numeric with type 'double' instead of 'integer'",
  strict = TRUE, fixed = TRUE)
expect_true(.is_type(x = 3.2, type = "double"))
expect_true(.is_type(x = 3.2, type = "numeric"))
expect_warning(
  expect_false(.is_type(x = 3.2, type = "character")),
  pattern = "is numeric with type 'double' instead of 'character'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(.is_type(x = 3.2, type = "factor")),
  pattern = "is numeric with type 'double' instead of being a factor",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(.is_type(x = 3.2, type = "list")),
  pattern = "is numeric with type 'double' instead of 'list'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(.is_type(x = "nco", type = "integer")),
  pattern = "has type 'character' instead of 'integer'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(.is_type(x = "nco", type = "double")),
  pattern = "has type 'character' instead of 'double'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(.is_type(x = "nco", type = "numeric")),
  pattern = "has type 'character' instead of being 'numeric'",
  strict = TRUE, fixed = TRUE)
expect_true(.is_type(x = "nco", type = "character"))
expect_warning(
  expect_false(.is_type(x = "nco", type = "factor")),
  pattern = "has type 'character' instead of being a factor",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(.is_type(x = "nco", type = "list")),
  pattern = "has type 'character' instead of 'list'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(.is_type(x = as.factor(3L), factors_are_integer = FALSE, type = "integer")),
  pattern = "is a factor instead of having type 'integer' but not being a factor",
  strict = TRUE, fixed = TRUE)
expect_true(.is_type(x = as.factor(3L), factors_are_integer = TRUE, type = "integer"))
expect_warning(
  expect_false(.is_type(x = as.factor(3L), type = "double")),
  pattern = "is a factor instead of having type 'double'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(.is_type(x = as.factor(3L), type = "numeric")),
  pattern = "is a factor instead of being 'numeric'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(.is_type(x = as.factor(3L), type = "character")),
  pattern = "is a factor instead of having type 'character'",
  strict = TRUE, fixed = TRUE)
expect_true(.is_type(x = as.factor(3L), type = "factor"))
expect_warning(
  expect_false(.is_type(x = as.factor(3L), type = "list")),
  pattern = "is a factor instead of having type 'list'",
  strict = TRUE, fixed = TRUE)
