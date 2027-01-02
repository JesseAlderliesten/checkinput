#### Create objects to use in tests ####
list_input <-  list("a", c("a", "b"), c("a", "b", "a"), c(3, 4))
list_output <- list("'a'", "'a', 'b'", "'a', 'b', 'a'", "'3', '4'")
list_input_zerolength <- list(NULL, character(0), numeric(0), logical(0), "")
list_output_zerolength <- list("'NULL'", "'character(0)'", "'numeric(0)'",
                               "'logical(0)'", "'\"\"'")
x_df <- data.frame(a = c(3.14, 6.28), b = 1:2)
x_df_out <- "'3.14', '6.28', '1', '2'"
x_fact_ind <- c(4:6, 5L)


#### Test the examples ####
expect_identical(paste_quoted(c(3, 4)), "'3', '4'")
expect_identical(paste_quoted(NULL), "'NULL'")
expect_identical(paste_quoted(logical(0)), "'logical(0)'")
expect_identical(paste_quoted(""), "'\"\"'")
expect_identical(paste_quoted(NA), "'NA'")
expect_identical(paste_quoted(NA_real_), "'NA_real_'")

expect_identical(
  paste_quoted(as.factor(c("a", NA_character_, "a"))),
  "'a', 'NA', 'a'")
expect_identical(
  paste_quoted(as.factor(c(TRUE, FALSE, NA, TRUE))),
  "'TRUE', 'FALSE', 'NA', 'TRUE'")
expect_identical(
  paste_quoted(as.factor(c(1, NA_real_, 1))),
  "'1', 'NA', '1'")

# This changed in R 4.2.0, with the NEWS-entry 'Deparsing no longer remaps
# attribute names dim, dimnames, levels, names and tsp to historical
# S-compatible names (which structure() maps back).'
if(getRversion() < "4.2.0") {
  expect_true(
    identical(
      paste_quoted(as.factor(logical(0))),
      "'structure(integer(0), .Label = character(0), class = \"factor\")'")
  )
}

if(getRversion() >= "4.2.0") {
  expect_true(
    identical(
      paste_quoted(as.factor(logical(0))),
      "'structure(integer(0), levels = character(0), class = \"factor\")'")
  )
}


#### Tests ####
expect_identical(paste_quoted(c(a = 3, b = 4)), "'3', '4'")

for(index in seq_along(list_input)) {
  expect_identical(paste_quoted(list_input[[index]]), list_output[[index]])
  expect_identical(
    paste_quoted(factor(list_input[[index]], exclude = NULL)),
    list_output[[index]]
  )
}

expect_identical(paste_quoted(NA), "'NA'")
expect_identical(paste_quoted(NA_character_), "'NA_character_'")
expect_identical(paste_quoted(numeric(0)), "'numeric(0)'")
expect_identical(paste_quoted(NA_integer_), "'NA_integer_'")
expect_identical(paste_quoted(NA_real_), "'NA_real_'")
expect_identical(paste_quoted(NaN), "'NaN'")
expect_identical(paste_quoted(NA_character_), "'NA_character_'")
# no need to test factor(NA): that is converted to factor(NA_character_)
expect_identical(paste_quoted(factor(NA_character_, exclude = NULL)), "'NA'")

# This changed in R 4.2.0, with the NEWS-entry 'Deparsing no longer remaps
# attribute names dim, dimnames, levels, names and tsp to historical
# S-compatible names (which structure() maps back).'
if(getRversion() < "4.2.0") {
  expect_true(
    identical(
      paste_quoted(as.factor(NULL)),
      "'structure(integer(0), .Label = character(0), class = \"factor\")'")
  )
}
if(getRversion() >= "4.2.0") {
  expect_true(
    identical(
      paste_quoted(as.factor(NULL)),
      "'structure(integer(0), levels = character(0), class = \"factor\")'")
  )
}

expect_identical(paste_quoted(logical(0)), "'logical(0)'")
expect_identical(
  paste_quoted(c("a", "", "c", NA_character_)),
  "'a', '\"\"', 'c', 'NA_character_'")

expect_identical(
  paste_quoted(as.factor(letters[x_fact_ind])),
  "'d', 'e', 'f', 'e'")
expect_identical(
  paste_quoted(as.factor(x_fact_ind)),
  "'4', '5', '6', '5'")
expect_identical(
  paste_quoted(as.factor(x_fact_ind / 16)),
  "'0.25', '0.3125', '0.375', '0.3125'")

for(index_NULL in seq_along(list_input_zerolength)) {
  expect_identical(
    paste_quoted(list_input_zerolength[[index_NULL]]),
    list_output_zerolength[[index_NULL]])
}

for(x in list(x_df, as.list(x_df))) {
  expect_identical(paste_quoted(x), x_df_out)
}

expect_identical(paste_quoted(x_df), x_df_out)
expect_identical(paste_quoted(as.list(x_df)), x_df_out)
expect_identical(paste_quoted(vector(mode = "list")), "'list()'")

expect_identical(paste_quoted(as.matrix(x_df)), x_df_out)
expect_identical(paste_quoted(as.matrix(x_df)), x_df_out)

#### Remove objects used in tests ####
rm(index, index_NULL, list_input, list_input_zerolength, list_output,
   list_output_zerolength, x, x_df, x_df_out, x_fact_ind)
