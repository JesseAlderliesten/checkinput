#### Create objects to use in tests ####
false_true <- list(FALSE, TRUE)


#### Test the examples ####
expect_true(is_logical(x = TRUE))
expect_true(is_logical(x = NA, allow_NA = TRUE))

expect_warning(
  expect_false(is_logical(x = c(TRUE, TRUE), allow_NA = FALSE)),
  pattern = "has length '2' instead of '1'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_logical(x = 2, allow_NA = FALSE)),
  pattern = "is numeric with type 'double' instead of 'logical'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_logical(x = NA, allow_NA = FALSE)),
  pattern = "contains 'NA' while 'allow_NA' is 'FALSE'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_logical(x = NA_character_, allow_NA = TRUE)),
  pattern = "has type 'character' instead of 'logical'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_logical(matrix(TRUE))),
  pattern = "has dimensions 'c(1L, 1L)' instead of 'NULL'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_logical(data.frame(TRUE))),
  pattern = "has type 'list' instead of 'logical'",
  strict = TRUE, fixed = TRUE)


#### Tests ####
for(x in false_true) {
  for(allow_zerolength in false_true) {
    for(allow_NA in false_true) {
      expect_true(is_logical(x = x, allow_zerolength = allow_zerolength,
                             allow_NA = allow_NA))
    }
  }
}

for(allow_zerolength in false_true) {
  expect_warning(
    expect_false(is_logical(x = NULL, allow_zerolength = allow_zerolength)),
    pattern = "has type 'NULL' instead of 'logical'",
    strict = TRUE, fixed = TRUE)
}

expect_warning(
  expect_false(is_logical(x = NULL, allow_zerolength = FALSE)),
  pattern = "has type 'NULL' instead of 'logical'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_logical(x = numeric(0), allow_zerolength = FALSE)),
  pattern = "is numeric with type 'double' instead of 'logical'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_logical(x = character(0), allow_zerolength = FALSE)),
  pattern = "has type 'character' instead of 'logical'",
  strict = TRUE, fixed = TRUE)

for(x in list(c(TRUE, TRUE), c(TRUE, NA), c(NA, NA))) {
  expect_warning(
    expect_false(is_logical(x = x, allow_NA = TRUE)),
    pattern = "has length '2' instead of '1'",
    strict = TRUE, fixed = TRUE)
}

for(x in list(c(TRUE, NA), c(NA, NA))) {
  expect_warning(
    expect_false(is_logical(x = x, allow_NA = FALSE)),
    pattern = "has length '2' instead of '1'",
    strict = TRUE, fixed = TRUE)
}

for(x in list(NA_real_, NaN, -Inf, -314, 0, 314, Inf, numeric(0))) {
  expect_warning(
    expect_false(is_logical(x = x, allow_zerolength = TRUE, allow_NA = TRUE)),
    pattern = "is numeric with type 'double' instead of 'logical'",
    strict = TRUE, fixed = TRUE)
}

for(x in list(NA_character_, character(0), "", "nco")) {
  expect_warning(
    expect_false(is_logical(x = x, allow_zerolength = TRUE)),
    pattern = "has type 'character' instead of 'logical'",
    strict = TRUE, fixed = TRUE)
}

expect_warning(
  expect_false(is_logical(list(TRUE))),
  pattern = "has type 'list' instead of 'logical'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_logical(data.frame(a = TRUE))),
  pattern = "has type 'list' instead of 'logical'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_logical(matrix(TRUE))),
  pattern = "has dimensions 'c(1L, 1L)' instead of 'NULL'",
  strict = TRUE, fixed = TRUE)

# x for which return of is_logical() is equal to argument 'allow_zerolength'
expect_true(is_logical(x = logical(0), allow_zerolength = TRUE))
expect_warning(
  expect_false(is_logical(x = logical(0), allow_zerolength = FALSE)),
  pattern = "has length '0' while 'allow_zerolength' is 'FALSE'",
  strict = TRUE, fixed = TRUE)

# x for which return of is_logical() is equal to argument 'allow_NA'
expect_true(is_logical(x = NA, allow_NA = TRUE))
expect_warning(
  expect_false(is_logical(x = NA, allow_NA = FALSE)),
  pattern = "contains 'NA' while 'allow_NA' is 'FALSE'",
  strict = TRUE, fixed = TRUE)

##### respect 'call' #####
expect_silent(expect_false(is_logical(x = "a", call = NULL)))

##### Erroneous arguments #####
expect_error(is_logical(x = TRUE, allow_zerolength = NA),
             pattern = "isFALSE(allow_zerolength) || isTRUE(allow_zerolength)",
             fixed = TRUE)

expect_error(is_logical(x = TRUE, allow_NA = NA),
             pattern = "isFALSE(allow_NA) || isTRUE(allow_NA)",
             fixed = TRUE)


#### Remove objects used in tests ####
rm(allow_NA, allow_zerolength, false_true, x)
