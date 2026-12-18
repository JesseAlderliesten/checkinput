#### Create objects used in tests
x_char <- letters[c(1:2, 2:3)]
f <- factor(x_char)
f_empty <- factor(c("a", "", "c"))
f_zerolength <- factor()
f_na <- addNA(f)
f_na_vals <- factor(x = f, levels = levels(f)[1:2])
f_na_both <- addNA(f_na_vals)
f_unused <- factor(letters[1:2], levels = letters[1:3])
warn_non_char <- paste0("Levels of 'x' are not character according to",
                        " 'all_characters(x, allow_empty = FALSE,",
                        "\nallow_zerolength = FALSE, allow_NA = FALSE)':\n")
warn_unused <- "Levels of 'x' are not present as values:\n"


#### Tests ####
##### factor #####
expect_warning(
  expect_false(is_factor(x_char)),
  pattern = paste0("'x' is not a factor: ", deparse(x_char)),
  strict = TRUE, fixed = TRUE)

##### empty levels #####
expect_warning(
  expect_false(is_factor(f_empty, allow_empty = FALSE)),
  pattern = paste0(warn_non_char, "'\"\"'"),
  strict = TRUE, fixed = TRUE)
expect_silent(
  expect_true(is_factor(f_empty, allow_empty = TRUE))
)

##### zerolength levels #####
expect_warning(
  expect_false(is_factor(f_zerolength, allow_zerolength = FALSE)),
  pattern = paste0(warn_non_char, "'character(0)'"),
  strict = TRUE, fixed = TRUE)
expect_silent(
  expect_true(is_factor(f_zerolength, allow_zerolength = TRUE))
)

##### NA levels #####
expect_silent(
  expect_true(is_factor(f_na, allow_NA = TRUE, allow_unused = TRUE))
)
expect_warning(
  expect_false(is_factor(f_na, allow_NA = FALSE, allow_unused = TRUE)),
  pattern = paste0(warn_non_char, "'NA_character_'"),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_factor(f_na, allow_NA = TRUE, allow_unused = FALSE)),
  pattern = paste0(warn_unused, "'NA_character_'"),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_factor(f_na, allow_NA = FALSE, allow_unused = FALSE)),
  pattern = paste0(warn_non_char, "'NA_character_'"),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_factor(f_na, allow_NA = FALSE, allow_unused = FALSE)),
  pattern = paste0(warn_unused, "'NA_character_'"),
  strict = TRUE, fixed = TRUE)


##### NA values #####
expect_warning(
  expect_false(is_factor(f_na_vals, allow_NA_vals = FALSE)),
  pattern = "'x' contains 'NA'", strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_factor(f_na_vals, allow_NA_vals = TRUE, allow_NA_unrepaired = FALSE)),
  pattern = "'NA' is present as value in 'x' but not as level", strict = TRUE, fixed = TRUE)
expect_silent(expect_true(is_factor(f_na_vals, allow_NA_vals = TRUE, allow_NA_unrepaired = TRUE)))

##### NA levels and values #####
expect_warning(
  expect_false(is_factor(f_na_both, allow_NA = FALSE, allow_NA_vals = FALSE)),
  pattern = paste0(warn_non_char, "'NA_character_'"),
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_factor(f_na_both, allow_NA = FALSE, allow_NA_vals = FALSE)),
  pattern = "'x' contains 'NA'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_factor(f_na_both, allow_NA = FALSE, allow_NA_vals = TRUE)),
  pattern = paste0(warn_non_char, "'NA_character_'"),
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_factor(f_na_both, allow_NA = TRUE, allow_NA_vals = FALSE)),
  pattern = "'x' contains 'NA'",
  strict = TRUE, fixed = TRUE)
expect_silent(
  expect_true(is_factor(f_na_both, allow_NA = TRUE, allow_NA_vals = TRUE))
)

##### empty and NA levels #####
expect_warning(
  expect_false(is_factor(c(f_empty, f_na), allow_empty = FALSE, allow_NA = FALSE)),
  pattern = paste0(warn_non_char, "'\"\"', 'NA_character_'"),
  strict = TRUE, fixed = TRUE)
expect_silent(
  expect_true(is_factor(c(f_empty, f_na), allow_empty = TRUE, allow_NA = TRUE))
)

##### unused levels #####
expect_warning(
  expect_false(is_factor(f_unused, allow_unused = FALSE)),
  pattern = paste0(warn_unused, "'c'"),
  strict = TRUE, fixed = TRUE)
expect_silent(expect_true(is_factor(f_unused, allow_unused = TRUE)))

##### unused and NA levels #####
expect_warning(
  expect_false(is_factor(addNA(f_unused), allow_NA = TRUE, allow_unused = FALSE)),
  pattern = paste0(warn_unused, "'c', 'NA_character_'"),
  strict = TRUE, fixed = TRUE)
expect_silent(expect_true(
  is_factor(addNA(f_unused), allow_NA = TRUE, allow_unused = TRUE)
))

##### unused levels and NA values #####
expect_warning(
  expect_false(is_factor(factor(f_na_vals, levels = letters[1:3]),
                         allow_NA = TRUE, allow_NA_vals = TRUE,
                         allow_unused = FALSE)),
  pattern = paste0(warn_unused, "'c'"),
  strict = TRUE, fixed = TRUE)
expect_silent(expect_true(
  is_factor(factor(f_na_vals, levels = letters[1:3]),
            allow_NA = TRUE, allow_NA_vals = TRUE, allow_unused = TRUE)
))
expect_silent(expect_true(
  is_factor(factor(f_na_vals, levels = letters[1:3]),
            allow_NA = TRUE, allow_NA_vals = TRUE, allow_NA_unrepaired = TRUE, allow_unused = TRUE)
))

##### unused and NA levels and values #####
expect_warning(
  expect_false(is_factor(addNA(f_unused), allow_NA = TRUE, allow_unused = FALSE)),
  pattern = paste0(warn_unused, "'c'"),
  strict = TRUE, fixed = TRUE)
expect_silent(expect_true(is_factor(addNA(f_unused), allow_NA = TRUE, allow_unused = TRUE)))

##### Arguments that should result in an error #####
expect_error(
  is_factor(x = f, allow_empty = NA),
  pattern = "is_logical(allow_empty) is not TRUE", fixed = TRUE)
expect_error(
  is_factor(x = f, allow_empty = 1),
  pattern = "is_logical(allow_empty) is not TRUE", fixed = TRUE)

expect_error(
  is_factor(x = f, allow_zerolength = NA),
  pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE)
expect_error(
  is_factor(x = f, allow_zerolength = 1),
  pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE)

expect_error(
  is_factor(x = f, allow_NA = NA),
  pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE)
expect_error(
  is_factor(x = f, allow_NA = 1),
  pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE)

expect_error(
  is_factor(x = f, allow_NA_vals = NA),
  pattern = "is_logical(allow_NA_vals) is not TRUE", fixed = TRUE)
expect_error(
  is_factor(x = f, allow_NA_vals = 1),
  pattern = "is_logical(allow_NA_vals) is not TRUE", fixed = TRUE)

expect_error(
  is_factor(x = f, allow_unused = NA),
  pattern = "is_logical(allow_unused) is not TRUE", fixed = TRUE)
expect_error(
  is_factor(x = f, allow_unused = 1),
  pattern = "is_logical(allow_unused) is not TRUE", fixed = TRUE)

expect_error(
  is_factor(x = f, allow_NA_unrepaired = NA),
  pattern = "is_logical(allow_NA_unrepaired) is not TRUE", fixed = TRUE)
expect_error(
  is_factor(x = f, allow_NA_unrepaired = 1),
  pattern = "is_logical(allow_NA_unrepaired) is not TRUE", fixed = TRUE)


#### Clean up
rm(f, f_empty, f_na, f_na_both, f_na_vals, f_unused, f_zerolength,
   warn_non_char, warn_unused, x_char)
