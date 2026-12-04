#### Create objects to use in tests ####
windows_reserved <- c("CON", "PRN", "AUX", "NUL", paste0("COM", 1:9),
                      paste0("LPT", 1:9))
windows_reserved <- c(windows_reserved, tolower(windows_reserved))
illegal_chars <- c('"', "*", "?", "|", "<", ">")
warn_windows_reserved <- "should not contain Windows-reserved names"
warn_space_dot <- "should not end with ' ' or '.'"
warn_not_end_slash <- "should not end with a slash or backslash"


#### Test the examples ####
expect_true(is_path(getwd()))
expect_true(is_path(fs::path_wd("abcd")))
expect_warning(
  expect_false(is_path(fs::path_wd("ab|cd"))),
  pattern = "should not contain '\"', '*'", fixed = TRUE)

expect_true(is_path(fs::path_wd("abcd.txt")))
expect_true(is_path(fs::path_wd("abcd.txt.gz")))
expect_true(is_path(fs::path_wd("abcd.gz")))

expect_silent(expect_true(is_path("D:/")))
expect_warning(
  expect_false(is_path(fs::path_wd("ab:cd"))),
  pattern = "should not contain ':'", fixed = TRUE)
expect_warning(
  expect_false(is_path(fs::path_wd("ab:cd.txt"))),
  pattern = "should not contain ':'", fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path_wd("ab|cd"))),
  pattern = "should not contain '\"', '*'", fixed = TRUE)
expect_warning(
  expect_false(is_path(fs::path_wd("ab|cd.txt"))),
  pattern = "should not contain '\"', '*'", fixed = TRUE)


#### Tests ####
##### require_sep #####
expect_warning(
  expect_false(is_path("abcd.txt", require_sep = TRUE)),
  pattern = "should contain file separators", strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_path(".txt", require_sep = TRUE)),
  pattern = "should contain file separators", strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_path(".gz", require_sep = TRUE)),
  pattern = "should contain file separators", strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_path("abcd", require_sep = TRUE)),
  pattern = "should contain file separators", strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_path("abcd.gz", require_sep = TRUE)),
  pattern = "should contain file separators", strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_path("abc.tx#", require_sep = TRUE)),
  pattern = "should contain file separators", strict = TRUE, fixed = TRUE)

expect_silent(expect_true(is_path("abcd.txt", require_sep = FALSE)))
expect_silent(expect_true(is_path(".txt", require_sep = FALSE)))
expect_silent(expect_true(is_path(".gz", require_sep = FALSE)))
expect_silent(expect_true(is_path("abcd", require_sep = FALSE)))
expect_silent(expect_true(is_path("abcd.gz", require_sep = FALSE)))
expect_silent(expect_true(is_path("abc.tx#", require_sep = FALSE)))

##### Relative paths #####
# See also section 'Illegal characters' below
expect_silent(expect_true(is_path("D:/")))
expect_silent(expect_true(is_path("D:/ab")))
expect_silent(expect_true(is_path("D:\\")))
expect_silent(expect_true(is_path("D:\\ab")))
expect_silent(expect_true(is_path("d:/")))
expect_silent(expect_true(is_path("d:/ab")))
expect_silent(expect_true(is_path("d:\\")))
expect_silent(expect_true(is_path("d:\\ab")))

# fs::path_ext_remove(filename) normalizes "C:" to "C:/", which in earlier
# versions led to the erroneous warning that the filename should not contain ':'.
expect_warning(
  expect_false(is_path("D:", require_sep = FALSE)),
  pattern = "should end in a slash", fixed = TRUE)
expect_silent(
  expect_true(is_path("D:abc", require_sep = FALSE))
)

expect_warning(
  expect_false(is_path("D:./abc", require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE, strict = TRUE
)
expect_warning(
  expect_false(is_path("D:.\\abc", require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE, strict = TRUE
)

expect_warning(
  expect_false(is_path("d:", require_sep = FALSE)),
  pattern = "should end in a slash", fixed = TRUE)
expect_silent(
  expect_true(is_path("d:abc", require_sep = FALSE))
)

##### Illegal characters #####
for(illegal_char in illegal_chars) {
  expect_warning(
    expect_false(is_path(paste0("ab", illegal_char, "cd"), require_sep = FALSE)),
    pattern = "should not contain '\"', '*'", fixed = TRUE)
  expect_warning(
    expect_false(is_path(paste0("ab", illegal_char, "cd.txt"), require_sep = FALSE)),
    pattern = "should not contain '\"', '*'", fixed = TRUE)
}

# See also section 'Relative paths' above
expect_silent(expect_true(is_path("ab:cd/efgh/file.txt", require_sep = FALSE)))

expect_warning(
  expect_false(is_path("abcd/ef:gh/file.txt", require_sep = FALSE)),
  pattern = "should not contain ':'", fixed = TRUE)

expect_warning(
  expect_false(is_path("abcd/efgh/fi:le.txt", require_sep = FALSE)),
  pattern = "should not contain ':'", fixed = TRUE)

expect_silent(expect_true(is_path("ab:cd/efgh", require_sep = FALSE)))

expect_warning(
  expect_false(is_path("abcd/ef:gh", require_sep = FALSE)),
  pattern = "should not contain ':'", fixed = TRUE)

expect_silent(expect_true(is_path("ab:cd/file.txt", require_sep = FALSE)))

expect_warning(
  expect_false(is_path("abcd/fi:le.txt", require_sep = FALSE)),
  pattern = "should not contain ':'", fixed = TRUE)

expect_silent(expect_true(is_path("ab:cd", require_sep = FALSE)))

expect_warning(
  expect_false(is_path("fi:le.txt", require_sep = FALSE)),
  pattern = "should not contain ':'", fixed = TRUE)

for(control_char in paste0("\005", "\025", "\035", "\177")) {
  expect_warning(
    expect_false(is_path(paste0("ab", control_char, "cd"), require_sep = FALSE)),
    pattern = "should not contain control characters", fixed = TRUE)

  expect_warning(
    expect_false(is_path(paste0("ab", control_char, "cd.txt"), require_sep = FALSE)),
    pattern = "should not contain control characters", fixed = TRUE)
}

##### Windows reserved names #####
# These are not allowed as path components but are allowed as filename
for(windows_name in windows_reserved) {
  expect_warning(
    expect_false(is_path(windows_name, require_sep = FALSE)),
    pattern = warn_windows_reserved, fixed = TRUE)

  expect_warning(
    expect_false(is_path(fs::path_wd("subdir", windows_name, "filename.txt"))),
    pattern = warn_windows_reserved, fixed = TRUE)

  expect_true(
    is_path(fs::path_wd("subdir", paste0(windows_name, ".txt"), "filename.txt")))

  expect_true(
    is_path(fs::path_wd("subdir", paste0(windows_name, ".txt"))))
}

# 'COM', 'COM0', 'LPT' and 'LPT0' are allowed as filename and as path component
for(windows_allowed in c("COM", "COM0", "LPT", "LPT0")) {
  expect_true(
    is_path(windows_allowed, require_sep = FALSE))

  expect_true(
    is_path(fs::path_wd("subdir", windows_allowed, "filename.txt")))

  expect_true(
    is_path(fs::path_wd("subdir", paste0(windows_allowed, ".txt"),
                        "filename.txt")))

  expect_true(
    is_path(fs::path_wd("subdir", paste0(windows_allowed, ".txt"))))
}

##### Spaces and dots #####
# Path components should not end with a space
expect_true(is_path(fs::path("a b", "def"), require_sep = FALSE))

expect_true(is_path(fs::path("a  b", "def"), require_sep = FALSE))

expect_warning(
  expect_false(is_path(fs::path("ab", " ", "def"), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path("ab", "  ", "def"), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path("ab ", "def"), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path("ab  ", "def"), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path("ab", "def "), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path("ab", "def "), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

# "." and ".." are only allowed as first path component
expect_true(is_path(fs::path(".", "a.b", "def"), require_sep = FALSE))

expect_true(is_path(fs::path("..", "a..b", "def"), require_sep = FALSE))

expect_warning(
  expect_false(is_path(fs::path("ab", "..", "def"), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path("ab", ".", "def"), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

# Path components should not end with a dot
expect_warning(
  expect_false(is_path("ab.", require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path("ab.", "def"), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path("ab..", "def"), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path("ab", "def."), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path("ab", "def.."), require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

# Filenames should not end with a space or a dot
expect_warning(
  expect_false(is_path("..txt", require_sep = FALSE)),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path_wd("subdir", "filename "))),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path_wd("subdir", "filename .txt"))),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path_wd("subdir", "filename."))),
  pattern = warn_space_dot, fixed = TRUE)

expect_warning(
  expect_false(is_path(fs::path_wd("subdir", "filename..txt"))),
  pattern = warn_space_dot, fixed = TRUE)

# Filenames should not start with a space or a hyphen
expect_silent(expect_true(is_path(fs::path_wd("subdir", " filename"))))

expect_warning(
  expect_false(is_path(fs::path_wd("subdir", " filename.txt"))),
  pattern = "should not start with ' ' (i.e., a space) or '-'", fixed = TRUE)

expect_silent(expect_true(is_path(fs::path_wd("subdir", "-filename"))))

expect_warning(
  expect_false(is_path(fs::path_wd("subdir", "-filename.txt"))),
  pattern = "should not start with ' ' (i.e., a space) or '-'", fixed = TRUE)

##### Temporary directory #####
expect_silent(expect_true(is_path(tempdir())))
expect_true(is_path(fs::path(tempdir(), "subdir")))


##### Successive file separators #####
# Need file.path() because fs::path_wd() removes successive file separators
expect_silent(
  expect_true(is_path(file.path("subdir", "/filename.txt"), require_sep = FALSE)))

expect_silent(
  expect_true(is_path(file.path("subdir", "\\filename.txt"), require_sep = FALSE)))

expect_silent(
  expect_true(is_path(file.path("subdir", "\\\\filename.txt"), require_sep = FALSE)))

##### Trailing file separators #####
# To prevent warning about successive file separators on MacOS and Ubuntu (where
# the paths will end in a slash)
path_in <- fs::path_wd("subdir", "filename.txt")
if(endsWith(path_in, suffix = "/")) {
  expect_warning(
    expect_false(is_path(path_in, require_sep = FALSE)),
    pattern = warn_not_end_slash, strict = TRUE, fixed = TRUE)
} else {
  expect_warning(
    expect_false(is_path(paste0(path_in, "/"), require_sep = FALSE)),
    pattern = warn_not_end_slash, strict = TRUE, fixed = TRUE)
}

expect_warning(
  expect_false(is_path(paste0(fs::path_wd("subdir", "filename.txt"), "/"))),
  pattern = warn_not_end_slash, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_path(paste0(fs::path_wd("subdir", "filename.txt"), "\\"))),
  pattern = warn_not_end_slash, strict = TRUE, fixed = TRUE)

##### Non-character input #####
expect_warning(
  expect_false(is_path(3, require_sep = FALSE)),
  pattern = "should be a non-empty, non-NA_character_ character string",
  fixed = TRUE)

expect_warning(
  expect_false(is_path(c("abc.txt", "def.html"), require_sep = FALSE)),
  pattern = "should be a non-empty, non-NA_character_ character string",
  fixed = TRUE)

expect_warning(
  expect_false(is_path(NA_character_, require_sep = FALSE)),
  pattern = "should be a non-empty, non-NA_character_ character string",
  fixed = TRUE)


#### Cleaning up ####
rm(control_char, illegal_char, illegal_chars, path_in, warn_not_end_slash,
   warn_space_dot, warn_windows_reserved, windows_allowed, windows_name,
   windows_reserved)
