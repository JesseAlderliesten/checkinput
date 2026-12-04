#### Create objects to use in tests ####
list_input <-  list("a", c("a", "b"), c("a", "b", "a"), c(3, 4))
list_output <- list("'a'", "'a', 'b'", "'a', 'b', 'a'", "'3', '4'")
list_input_zerolength <- list(NULL, character(0), numeric(0), logical(0), "")
list_output_zerolength <- list("'NULL'", "'character(0)'", "'double(0)'",
                               "'logical(0)'", "'\"\"'")
x_df <- data.frame(a = c(3.14, 6.28), b = 1:2)
x_df_out <- "'c(3.14, 6.28)', '1:2'"
x_fact_ind <- c(4:6, 5L)
x_fact <- as.factor(letters[x_fact_ind])
x_fact_int <- as.factor(x_fact_ind)
x_fact_num <- as.factor(x_fact_ind / 16)


#### Test the examples ####
expect_identical(paste_quoted(c(3, 4), collapse = ", "), "'3', '4'")
expect_warning(
  expect_identical(
    paste_quoted(c(a = 3, b = 4), collapse = ", "),
    "'3', '4'"),
  pattern = "'x' has names, these will be discarded. Use progutils::vect_to_char",
  strict = TRUE, fixed = TRUE)

expect_identical(paste_quoted(NULL, collapse = ", "), "'NULL'")
expect_identical(paste_quoted(NA_character_, collapse = ", "), "'NA_character_'")
expect_identical(paste_quoted(NA_real_, collapse = ", "), "'NA_double_'")
expect_identical(paste_quoted(numeric(0), collapse = ", "), "'double(0)'")
expect_identical(paste_quoted(c(3, 4), collapse = "\n"), "'3'\n'4'")


#### Test other sections ####
x <- c("a", "b")

# See also
expect_identical(toString(x), paste0(x, collapse = ", "))

# Note in the source code just before the return
collapse <- "h"
expect_identical(
  paste0(sQuote(x, q = FALSE), collapse = collapse),
  paste0("'", paste(x, collapse = paste0("'", collapse, "'")), "'")
)

#### Tests ####
for(index in seq_along(list_input)) {
  expect_identical(paste_quoted(x = list_input[[index]], collapse = ", "),
                   list_output[[index]])
  expect_identical(paste_quoted(x = factor(list_input[[index]], exclude = NULL),
                                collapse = ", "),
                   list_output[[index]])
}

expect_identical(paste_quoted(x = NA, collapse = ", "), "'NA'")
expect_identical(paste_quoted(x = NA_integer_, collapse = ", "), "'NA_integer_'")
expect_identical(paste_quoted(x = NA_real_, collapse = ", "), "'NA_double_'")
expect_identical(paste_quoted(x = NaN, collapse = ", "), "'NaN'")
expect_identical(paste_quoted(x = NA_character_, collapse = ", "),
                 "'NA_character_'")
expect_identical(paste_quoted(x = factor(NA, exclude = NULL), collapse = ", "),
                 "'NA_character_'")
expect_identical(
  paste_quoted(x = factor(NA_character_, exclude = NULL), collapse = ", "),
                 "'NA_character_'")

expect_identical(paste_quoted(x = NULL, collapse = ", "), "'NULL'")
expect_identical(paste_quoted(x = as.factor(NULL), collapse = ", "),
                 "'integer(0)'")
expect_identical(paste_quoted(logical(0), collapse = ", "), "'logical(0)'")
expect_silent(expect_identical(
  paste_quoted(c("a", "", "c", NA_character_), collapse = ", "),
                               "'a', '\"\"', 'c', 'NA_character_'"))

expect_silent(expect_identical(paste_quoted(x = x_fact, collapse = ", "),
                               "'d', 'e', 'f', 'e'"))
expect_silent(expect_identical(paste_quoted(x = x_fact_int, collapse = ", "),
                               "'4', '5', '6', '5'"))
expect_silent(expect_identical(paste_quoted(x = x_fact_num, collapse = ", "),
                               "'0.25', '0.3125', '0.375', '0.3125'"))

expect_error(
  paste_quoted(3, 4, collapse = ", "),
  pattern = "unused argument (4)", fixed = TRUE)

expect_error(
  paste_quoted(c(3, 4), 5:6, collapse = ", "),
  pattern = "unused argument (5:6)", fixed = TRUE)

expect_error(
  paste_quoted(c(3, 4), 5:6, 7, collapse = ", "),
  pattern = "unused arguments (5:6, 7)", fixed = TRUE)

expect_error(
  paste_quoted(c(3, 4), h = 5, 7, collapse = ", "),
  pattern = "unused arguments (h = 5, 7)", fixed = TRUE)

for(index_NULL in seq_along(list_input_zerolength)) {
  expect_silent(expect_identical(
    paste_quoted(list_input_zerolength[[index_NULL]], collapse = ", "),
    list_output_zerolength[[index_NULL]]))
}

for(x in list(x_df, as.list(x_df))) {
  expect_warning(
    expect_identical(paste_quoted(x), x_df_out),
    pattern = "as.vector(x, mode = \"character\") to convert 'x' of type list",
    strict = TRUE, fixed = TRUE)
}

expect_warning(
  expect_identical(paste_quoted(x_df), x_df_out),
  pattern = "'x' has dimnames, these will be discarded",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_identical(paste_quoted(as.list(x_df)), x_df_out),
  pattern = "'x' has names, these will be discarded. Use progutils::vect_to_char(x)",
  strict = TRUE, fixed = TRUE)

expect_silent(expect_identical(paste_quoted(vector(mode = "list")), "'list(0)'"))

expect_warning(
  expect_identical(paste_quoted(as.matrix(x_df)), "'3.14', '6.28', '1', '2'"),
  pattern = "'x' has dimnames, these will be discarded.",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_identical(paste_quoted(as.matrix(x_df)), "'3.14', '6.28', '1', '2'"),
  pattern = "as.vector(x, mode = \"character\") to convert 'x' of type double",
  strict = TRUE, fixed = TRUE)

expect_error(
  paste_quoted(c(3, 4), collapse = c("a", "b")),
  pattern = "is_character(collapse) is not TRUE", fixed = TRUE)

expect_error(
  paste_quoted(c(3, 4), collapse = 1),
  pattern = "is_character(collapse) is not TRUE", fixed = TRUE)


#### Remove objects used in tests ####
rm(collapse, index, index_NULL, list_input, list_input_zerolength, list_output,
   list_output_zerolength, x, x_df, x_df_out, x_fact, x_fact_ind, x_fact_int,
   x_fact_num)
