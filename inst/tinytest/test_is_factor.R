#### Create objects used in tests
x_char <- letters[c(1:2, 2:3)]
f <- factor(x_char)
f_empty <- factor(c("a", "", "c"))
f_zerolength <- factor()
f_na <- addNA(f)
f_na_vals <- factor(x = f, levels = levels(f)[1:2])
f_na_both <- addNA(f_na_vals)
f_unused <- factor(letters[1:2], levels = letters[1:3])
warn_double <- "is numeric with type 'double' instead of 'logical'"
warn_NA <- "contains 'NA' while 'allow_NA' is 'FALSE'"
warn_non_char <- paste0("has non-character levels according to",
                        " 'checkinput::all_characters(x, ...)': ")
warn_unused <- paste0("contains levels that are not present as values while",
                      " 'allow_unused' is 'FALSE':\n")


#### Tests ####
##### factor #####
expect_warning(
  expect_false(is_factor(x_char)),
  pattern = "is not a factor",
  strict = TRUE, fixed = TRUE)

##### empty levels #####
expect_warning(
  expect_false(is_factor(f_empty, allow_empty = FALSE)),
  pattern = paste0(warn_non_char, "'\"\"'"),
  strict = TRUE, fixed = TRUE)
expect_true(is_factor(f_empty, allow_empty = TRUE))

##### zerolength levels #####
expect_warning(
  expect_false(is_factor(f_zerolength, allow_zerolength = FALSE)),
  pattern = paste0(warn_non_char, "'character(0)'"),
  strict = TRUE, fixed = TRUE)
expect_true(is_factor(f_zerolength, allow_zerolength = TRUE))

##### NA levels #####
expect_true(is_factor(f_na, allow_NA = TRUE, allow_unused = TRUE))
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

##### NA values #####
expect_warning(
  expect_false(is_factor(f_na_vals, allow_NA_vals = FALSE)),
  pattern = "contains 'NA' while 'allow_NA_vals' is 'FALSE'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_factor(f_na_vals, allow_NA_vals = TRUE,
                         allow_NA_unrepaired = FALSE)),
  pattern = paste0("contains 'NA' as value but not as level while",
                   " 'allow_NA_unrepaired' is 'FALSE'"),
  strict = TRUE, fixed = TRUE)
expect_true(
  is_factor(f_na_vals, allow_NA_vals = TRUE, allow_NA_unrepaired = TRUE)
)

##### NA levels and values #####
expect_warning(
  expect_false(is_factor(f_na_both, allow_NA = FALSE, allow_NA_vals = FALSE)),
  pattern = paste0(warn_non_char, "'NA_character_'"),
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_factor(f_na_both, allow_NA = FALSE, allow_NA_vals = TRUE)),
  pattern = paste0(warn_non_char, "'NA_character_'"),
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    is_factor(f_na_both, allow_NA = TRUE, allow_NA_vals = FALSE)),
  pattern = "contains 'NA' while 'allow_NA_vals' is 'FALSE'",
  strict = TRUE, fixed = TRUE)

expect_true(
  is_factor(f_na_both, allow_NA = TRUE, allow_NA_vals = TRUE)
)


##### empty and NA levels #####
expect_warning(
  expect_false(is_factor(c(f_empty, f_na), allow_empty = FALSE,
                         allow_NA = FALSE)),
  pattern = paste0(warn_non_char, "'\"\"', 'NA_character_'"),
  strict = TRUE, fixed = TRUE)

expect_true(
  is_factor(c(f_empty, f_na), allow_empty = TRUE, allow_NA = TRUE)
)

##### unused levels #####
expect_warning(
  expect_false(is_factor(f_unused, allow_unused = FALSE)),
  pattern = paste0(warn_unused, "'c'"),
  strict = TRUE, fixed = TRUE)
expect_true(is_factor(f_unused, allow_unused = TRUE))

##### unused and NA levels #####
expect_warning(
  expect_false(is_factor(addNA(f_unused), allow_NA = TRUE, allow_unused = FALSE)),
  pattern = paste0(warn_unused, "'c', 'NA_character_'"),
  strict = TRUE, fixed = TRUE)
expect_true(
  is_factor(addNA(f_unused), allow_NA = TRUE, allow_unused = TRUE)
)

##### unused levels and NA values #####
expect_warning(
  expect_false(is_factor(factor(f_na_vals, levels = letters[1:3]),
                         allow_NA = TRUE, allow_NA_vals = TRUE,
                         allow_unused = FALSE)),
  pattern = paste0(warn_unused, "'c'"),
  strict = TRUE, fixed = TRUE)
expect_true(
  is_factor(factor(f_na_vals, levels = letters[1:3]),
            allow_NA = TRUE, allow_NA_vals = TRUE, allow_unused = TRUE)
)
expect_true(
  is_factor(factor(f_na_vals, levels = letters[1:3]),
            allow_NA = TRUE, allow_NA_vals = TRUE, allow_NA_unrepaired = TRUE,
            allow_unused = TRUE)
)

##### unused and NA levels and values #####
expect_warning(
  expect_false(is_factor(addNA(f_unused), allow_NA = TRUE, allow_unused = FALSE)),
  pattern = paste0(warn_unused, "'c'"),
  strict = TRUE, fixed = TRUE)
expect_true(is_factor(addNA(f_unused), allow_NA = TRUE, allow_unused = TRUE))

##### respect 'call' #####
expect_silent(expect_false(is_factor(x_char, call = NULL)))

##### Erroneous arguments #####
expect_warning(
  expect_error(
    is_factor(x = f, allow_empty = NA),
    pattern = "is_logical(allow_empty", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_factor(x = f, allow_empty = 1),
    pattern = "is_logical(allow_empty", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_factor(x = f, allow_zerolength = NA),
    pattern = "is_logical(allow_zerolength", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_factor(x = f, allow_zerolength = 1),
    pattern = "is_logical(allow_zerolength", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_factor(x = f, allow_NA = NA),
    pattern = "is_logical(allow_NA", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_factor(x = f, allow_NA = 1),
    pattern = "is_logical(allow_NA", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_factor(x = f, allow_NA_vals = NA),
    pattern = "is_logical(allow_NA_vals", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_factor(x = f, allow_NA_vals = 1),
    pattern = "is_logical(allow_NA_vals", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_factor(x = f, allow_NA_unrepaired = NA),
    pattern = "is_logical(allow_NA_unrepaired", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_factor(x = f, allow_NA_unrepaired = 1),
    pattern = "is_logical(allow_NA_unrepaired", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_factor(x = f, allow_unused = NA),
    pattern = "is_logical(allow_unused", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_factor(x = f, allow_unused = 1),
    pattern = "is_logical(allow_unused", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)


#### Clean up
rm(f, f_empty, f_na, f_na_both, f_na_vals, f_unused, f_zerolength, warn_double,
   warn_NA, warn_non_char, warn_unused, x_char)
