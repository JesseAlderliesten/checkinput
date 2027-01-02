x_mat <- matrix(1:6, nrow = 2)

#### tests ####
expect_true(has_dim(1:6, dim = NULL))
expect_warning(
  expect_false(has_dim(1:6, dim = c(1, 6))),
  pattern = "has dimensions 'NULL' instead of 'c(1, 6)'",
  strict = TRUE, fixed = TRUE)
expect_true(has_dim(matrix(1:6, nrow = 2), dim = c(2, 3)))
expect_warning(
  expect_false(has_dim(x_mat, dim = c(3, 2))),
  pattern = "has dimensions '2:3' instead of 'c(3, 2)'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(has_dim(x_mat)),
  pattern = "has dimensions '2:3' instead of 'NULL'",
  strict = TRUE, fixed = TRUE)

##### invalid input #####
expect_warning(
  expect_error(
    has_dim(x_mat, dim = "a"),
    pattern = "has_type(x = dim, type = \"numeric\"",
    fixed = TRUE),
  pattern = "has type 'character' instead of being 'numeric'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    has_dim(x_mat, dim = NA_character_),
    pattern = "has_type(x = dim, type = \"numeric\"",
    fixed = TRUE),
  pattern = "has type 'character' instead of being 'numeric'",
  strict = TRUE, fixed = TRUE)

expect_error(
  has_dim(x_mat, dim = numeric(0)),
  pattern = "length(dim) >= 2L is not TRUE",
  fixed = TRUE)

expect_error(
  has_dim(x_mat, dim = 2L),
  pattern = "length(dim) >= 2L is not TRUE",
  fixed = TRUE)

#### Cleaning up ####
rm(x_mat)
