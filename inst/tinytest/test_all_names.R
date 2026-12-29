#### Create objects to use in tests ####
##### Sets #####
y <- "b#"
x_invld_caught <- c(
  ".1a", "_0", "_0A", "_A", "_A0", "1a._", # invalid start
  "for", "NA", # reserved words
  c("a-b", "a1$", "a1._#", "ab#cd", "c/d")) # contain invalid characters
x_csv_df <- c("V1", "V234")
x_dupl <- c(".X", "X.", "ab", "a.", "A.X", "X.X")
x_invld <- c("", x_invld_caught)
x_invld_mn_made <- make.names(names = x_invld_caught)
# Use 'a1\\$' instead of 'a1$' to not require the pattern to end at '$'
x_invld_q <- paste0("'\"\"', '.1a', '_0', '_0A', '_A', '_A0', '1a._', 'for',",
                    " 'NA', 'a-b', 'a1\\$', 'a1._#', 'ab#cd', 'c/d'")

# Output of
# vctrs::vec_as_names(names = x_invld_caught, repair = "universal_quiet")
x_invld_vcsnm_repaired <- c("..1a", "._0", "._0A", "._A", "._A0", "..1a._",
                            ".for", ".NA", "a.b", "a1.", "a1._.", "ab.cd", "c.d")
x_mknm <- c(
  # started with a dot followed by a number: c(X0.3", "X0.33")
  make.names(c(.3, .33)),
  # started with a digit: c("X1.1", "X3.1")
  make.names(c("1.1", "3.1")))
x_mknm_q <- paste_quoted(x_mknm)
x_mknm_csv <- c(
  # first empty column with read.csv(x, header = TRUE): "X.1"
  make.names(rep("", 2L), unique = TRUE)[2L],
  "X.2", "X.234") # read.csv(x, header = TRUE): 3rd and 235th unnamed column
x_mknm_csv_q <- paste_quoted(x_mknm_csv)
# c("X1", "X3", "X33"): consisted only of digits;
# c("X0", "X00", "X03", "X013", "X033"): consisted only of digits;
# c("X0cc", "X00cc", "X03cc", "X033cc", "X3cc", "X33cc", "X0.3cc", "X0.33cc"):
# started with a digit; c("X_", "X_.", "X_ab", "X_3b"): started with an underscore;
# c("X.0", "X.00", "X.03"): started with a dot followed by a number;
# c("X.0a", "X.03a"): started with a dot followed by a number;
# c("FALSE.", "for.", "NA.", "TRUE.", "while."): were reserved words
x_mknm_false <- make.names(
  c(".0", ".00", ".03", ".03a", ".0a", "_", "_.", "_3b", "_ab", "0", "0.33cc",
    "0.3cc", "00", "00cc", "013", "03", "033", "033cc", "03cc", "0cc", "1", "3",
    "33", "33cc", "3cc", "FALSE", "for", "NA", "TRUE", "while"))
# "TRUE..1": a reserved word; c(".X.1", ".X.2", "X..1", "X..2", "XX.1", "XX.2",
# "a..1", "a..2", "A.X.1", "A.X.2", "X.X.1", "X.X.2", "Xa.1", "Xa.2")
x_mknm_true <- make.names(names = rep(x = x_dupl, each = 3L), unique = TRUE)
x_mknm_true <- c(make.names(rep(TRUE, 2L), unique = TRUE)[-1L],
                 x_mknm_true[!(x_mknm_true %in% x_dupl)], "c..1", "c..314")
x_mknm_true_q <- paste_quoted(x_mknm_true)
# Partly from help(vctrs::vec_as_names) and their test suite
x_mknm_true_vcsnm <- c(
  # or vctrs::vec_as_names(as.character(c(1:3)), repair = "universal")
  make.names(rep("..", 4L), unique = TRUE)[-1L], # is c("...1", "...2", "...3")
  # or vctrs::vec_as_names(rep("if", 2L), repair = "universal")
  make.names(rep("&if<=", 3L), unique = TRUE)[-1L], # is c(".if...1", ".if...2")
  "a...2", "X...11")
x_mknm_true_vcsnm_q <- paste_quoted(x_mknm_true_vcsnm)
x_mknm_vcsnm <- "X0...11"
x_susp_dot <- c("..a..", ".a", ".a.", ".V1", ".V234", "a...03", "V1.", "V234.",
                "X..", "X..X", "X.A", "X.a2", "X.b.", "X.X.X")
x_susp_undersc <- c(".a1_", "a.1_", "a1._", "X._")
x_susp_undersc_q <- paste_quoted(x_susp_undersc)
# From help(vctrs::vec_as_names) and their test suite, created by
# vctrs::vec_as_names(c("0a", "1a", "22c", "2fa", "_", "_0", "_a.", "_a1",
#                       "_foo", "_z", FALSE, "for", "if", "Inf", "NA_real_",
#                       "TRUE", "#$3##"), repair = "universal")
x_vcsnm <- c("..0a", "..1a", "..22c", "..2fa", "..3..", "._", "._0", "._a.",
             "._a1", "._foo", "._z", ".FALSE", ".for", ".if", ".Inf",
             ".NA_real_", ".TRUE")
x_vcsnm_q <- paste_quoted(x_vcsnm)
x_vld <- c("a", "A", "C", "nco", "V", "V0", "V03", "v1", "V1V", "V234V", "VV1",
           "VV234", "x", "x0", "Xa", "XX")
x_vld_undersc <- c("g_hi", "V_", "V0_3", "V1V_", "V2_34V", "VV_1", "VV_234")

##### Messages and warnings #####
use_mknm <- ".\nUse '.+ <- make.names\\(.+, unique = TRUE)"
use_mknm_mult <- ".\nUse 'make.names\\(.+, unique = TRUE)"
warn_dupl <- "occur more than once: "
warn_suspicious <- "contains suspicious names: "
warn_syntax <- "contains syntactically invalid names: "
note_mknm_dots <- paste0("\n\\(it does not adjust names that consist of only",
                         " dots or of two dots followed by a number)")
warn_mknm <- ", unique = TRUE)' to create unique, syntactically valid names"


#### Test the examples ####
valid_names <- c("a", "b2a")
expect_true(all_names(x = valid_names, warn = TRUE))
expect_warning(
  expect_false(all_names(x = c(valid_names, valid_names[1L]), warn = TRUE)),
  pattern = paste0(warn_dupl, "'a'", use_mknm_mult),
  strict = TRUE, fixed = FALSE)

invalid_names <- c("a", "ab#cd", "", "for")
expect_warning(
  expect_false(all_names(x = invalid_names, warn = TRUE)),
  pattern = paste0(warn_syntax, paste_quoted(invalid_names[-1]), use_mknm,
                   "' to create unique, syntactically valid names"),
  strict = TRUE, fixed = FALSE)

expect_warning(
  expect_false(all_names(x = make.names(invalid_names), warn = TRUE)),
  pattern = paste0(warn_suspicious, "'ab.cd', 'X', 'for.'"),
  strict = TRUE, fixed = FALSE)

expect_warning(
  expect_false(all_names(x = make.names(c("..", "..23")), warn = TRUE)),
  pattern = paste0(warn_syntax, "'..', '..23'"),
  strict = TRUE, fixed = FALSE)

x_susp_example <- c("e.2", "a.1b", ".TRUE", "..22c", "a...2",
                    "V3", "X.2", "X0...11", "X0.3", "X3")
expect_warning(
  expect_false(all_names(x = x_susp_example, warn = TRUE)),
  pattern = paste0(warn_suspicious, paste_quoted(x_susp_example)),
  strict = TRUE, fixed = TRUE)

expect_silent(expect_true(all_names(x = "abc_def", warn = TRUE)))

expect_warning(
  expect_false(all_names(x = names(1:3), warn = TRUE)),
  pattern = "has type 'NULL' instead of 'character'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(13, warn = TRUE)),
  pattern = "is numeric with type 'double' instead of 'character'",
  strict = TRUE, fixed = TRUE)


#### Test documentation ####
expect_identical(make.names(c("...", "..3"), unique = TRUE), c("...", "..3"))
expect_identical(make.names(c("a", "a"), unique = TRUE), c("a", "a.1"))
expect_identical(colnames(data.frame(t(1:3))), c("X1", "X2", "X3"))
expect_identical(colnames(as.data.frame(t(1:3))), c("V1", "V2", "V3"))


#### Test some sets ####
expect_identical(c(x_vld, x_vld_undersc), make.names(c(x_vld, x_vld_undersc)))
expect_true(all(is.na(x_invld) | (x_invld != make.names(x_invld))))

expect_silent(expect_identical(make.names(x_susp_dot), x_susp_dot))
expect_silent(expect_identical(make.names(x_susp_undersc), x_susp_undersc))


#### Test the used patterns ####
# Names that consist of all dots are syntactically invalid but were handled
# separately before version 2.0.0.
expect_warning(
  expect_false(all_names("..", warn = TRUE)),
  pattern = paste0(warn_syntax, paste_quoted("..")),
  strict = TRUE)

# Catch using a dot (i.e., 'any character') instead of a literal dot to create
# bool_susp_csv
expect_silent(expect_true(all_names(x = "Xa123", warn = TRUE)))

# Catch using any digit instead of digits one to nine for first digit to create
# bool_susp_csv_dataframe
expect_silent(expect_true(all_names(x = "V023")))

# Catch using dots (i.e., 'any character') instead of literal dots
expect_silent(expect_true(all_names(x = "abc123", warn = TRUE)))


#### Tests ####
##### Non-character-vector #####
expect_warning(
  expect_false(all_names(x = NA, warn = TRUE)),
  pattern = "has type 'logical' instead of 'character'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(
    all_names(x = as.matrix(data.frame(a = "nco", stringsAsFactors = FALSE)),
              warn = TRUE)),
  pattern = "has dimensions c(1L, 1L) instead of 'NULL'",
  strict = TRUE, fixed = TRUE)

for(x in list(data.frame(a = "nco", stringsAsFactors = FALSE), list(a = "abc"),
              list())) {
  expect_warning(
    expect_false(all_names(x = x, warn = TRUE)),
    pattern = "has type 'list' instead of 'character'",
    strict = TRUE, fixed = TRUE)
}

expect_warning(
  expect_false(all_names(x = 314, warn = TRUE)),
  pattern = "is numeric with type 'double' instead of 'character'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = NA_character_, warn = TRUE)),
  pattern = paste0(warn_syntax, paste_quoted(NA_character_)),
  strict = TRUE, fixed = TRUE)

##### Zero-length values #####
expect_warning(
  expect_false(all_names(x = NULL, warn = TRUE)),
  pattern = "has type 'NULL' instead of 'character'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = character(0), warn = TRUE)),
  pattern = "has length '0' while 'allow_zerolength' is 'FALSE'",
  strict = TRUE, fixed = TRUE)

##### Duplicated values #####
expect_warning(
  expect_false(all_names(x = c(x_vld, x_vld[c(2, 3)]), warn = TRUE)),
  pattern = paste0(warn_dupl, paste_quoted(x_vld[c(2, 3)])),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = c(x_invld, x_invld[c(2, 3)]), warn = TRUE)),
  pattern = paste0(warn_dupl, paste_quoted(x_invld[c(2, 3)]), use_mknm_mult),
  strict = TRUE, fixed = FALSE)

expect_warning(
  expect_false(all_names(x = c(x_susp_dot, x_susp_dot[c(2, 3)]), warn = TRUE)),
  pattern = paste0(warn_dupl, paste_quoted(x_susp_dot[c(2, 3)])),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = c(x_vld_undersc, x_vld_undersc[c(2, 3)]), warn = TRUE)),
  pattern = paste0(warn_dupl,
                   paste_quoted(x_vld_undersc[c(2, 3)]),
                   use_mknm_mult),
  strict = TRUE, fixed = FALSE)

##### Valid and invalid names #####
expect_silent(expect_true(all_names(x = c(x_vld, x_vld_undersc), warn = TRUE)))

# Invalid names are not created by make.names(), so should not be suspicious
expect_warning(
  expect_false(
    all_names(x = c(x_vld, x_vld_undersc, x_invld), warn = TRUE)
  ),
  pattern = paste0(warn_syntax, x_invld_q, use_mknm_mult),
  strict = TRUE, fixed = FALSE)

expect_warning(
  expect_false(all_names(x = "", warn = TRUE)),
  pattern = paste0(warn_syntax, paste_quoted(""), use_mknm_mult),
  strict = TRUE, fixed = FALSE)

##### Only dots or patterned dots #####
for(x in list(".", "..", "...", "....")) {
  expect_warning(
    expect_false(all_names(x = x, warn = TRUE)),
    pattern = paste0(warn_syntax, paste_quoted(x)),
    strict = TRUE, fixed = TRUE)
}

for(x in list("..1", "..314")) {
  expect_warning(
    expect_false(all_names(x = x, warn = TRUE)),
    pattern = paste0(warn_syntax, paste_quoted(x)),
    strict = TRUE, fixed = TRUE)
}

##### Suspicious names #####
expect_warning(
  # Also created by read.csv(x, header = TRUE) to name the first unnamed column
  expect_false(all_names(x = make.names(""), warn = TRUE)), # "X"
  pattern = paste0(warn_suspicious, "'X'"),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_csv_df, warn = TRUE)),
  pattern = paste0(warn_suspicious, paste_quoted(x_csv_df)),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_invld_mn_made, warn = TRUE)),
  pattern = paste0(warn_suspicious, paste_quoted(x_invld_mn_made)),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_invld_vcsnm_repaired, warn = TRUE)),
  pattern = paste0(warn_suspicious, paste_quoted(x_invld_vcsnm_repaired)),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_mknm_false, warn = TRUE)),
  pattern = paste0(warn_suspicious, paste_quoted(x_mknm_false)),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_mknm_true, warn = TRUE)),
  pattern = paste0(warn_suspicious, x_mknm_true_q),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_mknm, warn = TRUE)),
  pattern = paste0(warn_suspicious, x_mknm_q),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_mknm_csv, warn = TRUE)),
  pattern = paste0(warn_suspicious, x_mknm_csv_q),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_mknm_true_vcsnm, warn = TRUE)),
  pattern = paste0(warn_suspicious, x_mknm_true_vcsnm_q),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_mknm_vcsnm, warn = TRUE)),
  pattern = paste0(warn_suspicious, paste_quoted(x_mknm_vcsnm)),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_susp_dot, warn = TRUE)),
  pattern = paste0(warn_suspicious, paste_quoted(x_susp_dot)),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_vcsnm, warn = TRUE)),
  pattern = paste0(warn_suspicious, x_vcsnm_q),
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(all_names(x = x_susp_undersc, warn = TRUE)),
  pattern = paste0(warn_suspicious, x_susp_undersc_q),
  strict = TRUE, fixed = TRUE)

##### Mix #####
expect_warning(
  expect_false(
    all_names(x = c(x_invld, x_vld, x_vld_undersc, x_mknm, x_mknm_csv,
                    x_mknm_true, x_mknm_true_vcsnm, x_vcsnm), warn = TRUE)
  ),
  pattern = paste0(warn_syntax, x_invld_q, use_mknm_mult),
  strict = TRUE, fixed = FALSE)

expect_warning(
  expect_false(
    all_names(x = c(x_vld, x_mknm, x_mknm_csv, x_mknm_true, x_mknm_true_vcsnm,
                    x_vcsnm, x_vld_undersc, x_invld), warn = TRUE)
  ),
  pattern = paste0(warn_syntax, x_invld_q, use_mknm_mult),
  strict = TRUE, fixed = FALSE)

##### Warning messages #####
x <- "a#"
expect_warning(
  expect_false(all_names(x, warn = TRUE)),
  pattern = paste0(warn_syntax, "'a#'.\nUse 'x <- make.names(x", warn_mknm),
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_names(y, warn = TRUE)),
  pattern = paste0(warn_syntax, "'b#'.\nUse 'y <- make.names(y", warn_mknm),
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_names(c(x, y), warn = TRUE)),
  pattern = paste0(warn_syntax, "'a#', 'b#'.\nUse 'make.names(c(x, y)",
                   warn_mknm),
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_names("a#", warn = TRUE)),
  pattern = paste0(warn_syntax, "'a#'.\nUse 'make.names(\"a#\"", warn_mknm),
  strict = TRUE, fixed = TRUE)

##### Erroneous input #####
expect_warning(
  expect_error(all_names(x = "a", warn = NA),
               pattern = "is_logical(warn",
               fixed = TRUE),
  pattern = "contains 'NA' while 'allow_NA' is 'FALSE'",
  strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(all_names(x = "a", warn = 1),
               pattern = "is_logical(warn",
               fixed = TRUE),
  pattern = "is numeric with type 'double' instead of 'logical'",
  strict = TRUE, fixed = TRUE)


#### Remove objects used in tests ####
rm(invalid_names, note_mknm_dots, use_mknm, use_mknm_mult, valid_names,
   warn_dupl, warn_mknm, warn_suspicious, warn_syntax, x, x_csv_df,
   x_dupl, x_invld, x_invld_caught, x_invld_mn_made, x_invld_q,
   x_invld_vcsnm_repaired, x_mknm, x_mknm_csv, x_mknm_csv_q, x_mknm_false,
   x_mknm_q, x_mknm_true, x_mknm_true_q, x_mknm_true_vcsnm, x_mknm_true_vcsnm_q,
   x_mknm_vcsnm, x_susp_dot, x_susp_example, x_susp_undersc, x_susp_undersc_q,
   x_vcsnm, x_vcsnm_q, x_vld, x_vld_undersc, y)
