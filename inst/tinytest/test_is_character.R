#### Create objects to use in tests ####
false_true <- list(FALSE, TRUE)
warn_NA <- "contains 'NA' while 'allow_NA' is 'FALSE'"


#### Test the examples ####
expect_true(is_character(x = "a"))
expect_true(all_characters(x = c("a", "b")))
expect_true(is_character(x = NA_character_, allow_NA = TRUE))
expect_warning(
  expect_false(is_character(x = NA, allow_NA = TRUE)),
  pattern = "has type 'logical' instead of 'character'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_character(x = c("a", "b"))),
  pattern = "has length '2' instead of '1'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_character(x = 2)),
  pattern = "is numeric with type 'double' instead of 'character'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_character(x = NA_character_)),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_character(x = factor("a"))),
  pattern = "is a factor instead of having type 'character'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_characters(x = matrix("a"))),
  pattern = "has dimensions 'c(1L, 1L)' instead of 'NULL'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_characters(x = data.frame("a"))),
  pattern = "has type 'list' instead of 'character'",
  strict = TRUE, fixed = TRUE)


#### Tests ####
for(x in list("nco", c("nco", "ibf"))) {
  for(allow_empty in false_true) {
    for(allow_zerolength in false_true) {
      for(allow_NA in false_true) {
        expect_true(
          all_characters(x = x, allow_empty = allow_empty,
                         allow_zerolength = allow_zerolength,
                         allow_NA = allow_NA))
      }
    }
  }
}

expect_warning(
  expect_false(
    all_characters(x = NULL, allow_empty = allow_empty,
                   allow_zerolength = allow_zerolength,
                   allow_NA = allow_NA)
  ),
  pattern = "has type 'NULL' instead of 'character'",
  strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(
    is_character(x = NULL, allow_empty = allow_empty,
                 allow_zerolength = allow_zerolength,
                 allow_NA = allow_NA)
  ),
  pattern = "has type 'NULL' instead of 'character'",
  strict = TRUE, fixed = TRUE)

for(x in list(numeric(0), NaN, NA_real_, -Inf, -314, 0, 314, Inf)) {
  for(allow_empty in false_true) {
    for(allow_zerolength in false_true) {
      for(allow_NA in false_true) {
        expect_warning(
          expect_false(
            all_characters(x = x, allow_empty = allow_empty,
                           allow_zerolength = allow_zerolength,
                           allow_NA = allow_NA)
          ),
          pattern = "is numeric with type 'double' instead of 'character'",
          strict = TRUE, fixed = TRUE)

        expect_warning(
          expect_false(
            is_character(x = x, allow_empty = allow_empty,
                         allow_zerolength = allow_zerolength,
                         allow_NA = allow_NA)
          ),
          pattern = "is numeric with type 'double' instead of 'character'",
          strict = TRUE, fixed = TRUE)
      }
    }
  }
}

for(x in list(FALSE, TRUE, NA)) {
  for(allow_empty in false_true) {
    for(allow_zerolength in false_true) {
      for(allow_NA in false_true) {
        expect_warning(
          expect_false(all_characters(x = x, allow_empty = allow_empty,
                                      allow_zerolength = allow_zerolength,
                                      allow_NA = allow_NA)),
          pattern = "has type 'logical' instead of 'character'",
          strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(is_character(x = x, allow_empty = allow_empty,
                                    allow_zerolength = allow_zerolength,
                                    allow_NA = allow_NA)),
          pattern = "has type 'logical' instead of 'character'",
          strict = TRUE, fixed = TRUE)
      }
    }
  }
}

for(x in list(list(), data.frame(a = "nco"), list("nco"))) {
  for(allow_empty in false_true) {
    for(allow_zerolength in false_true) {
      for(allow_NA in false_true) {
        expect_warning(
          expect_false(all_characters(x = x, allow_empty = allow_empty,
                                      allow_zerolength = allow_zerolength,
                                      allow_NA = allow_NA)),
          pattern = "has type 'list' instead of 'character'",
          strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(is_character(x = x, allow_empty = allow_empty,
                                    allow_zerolength = allow_zerolength,
                                    allow_NA = allow_NA)),
          pattern = "has type 'list' instead of 'character'",
          strict = TRUE, fixed = TRUE)
      }
    }
  }
}

for(allow_empty in false_true) {
  for(allow_zerolength in false_true) {
    for(allow_NA in false_true) {
      expect_warning(
        expect_false(all_characters(x = matrix("nco"), allow_empty = allow_empty,
                                    allow_zerolength = allow_zerolength,
                                    allow_NA = allow_NA)),
        pattern = "has dimensions 'c(1L, 1L)' instead of 'NULL'",
        strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(is_character(x = matrix("nco"), allow_empty = allow_empty,
                                  allow_zerolength = allow_zerolength,
                                  allow_NA = allow_NA)),
        pattern = "has dimensions 'c(1L, 1L)' instead of 'NULL'",
        strict = TRUE, fixed = TRUE)
    }
  }
}

for(allow_empty in false_true) {
  for(allow_NA in false_true) {
    expect_warning(
      expect_false(
        is_character(x = c("nco", "ibf"), allow_empty = allow_empty,
                     allow_zerolength = TRUE,
                     allow_NA = allow_NA)),
      pattern = "has length '2' instead of '0' or '1'",
      strict = TRUE, fixed = TRUE)
    expect_warning(
      expect_false(
        is_character(x = c("nco", "ibf"), allow_empty = allow_empty,
                     allow_zerolength = FALSE,
                     allow_NA = allow_NA)),
      pattern = "has length '2' instead of '1'",
      strict = TRUE, fixed = TRUE)
  }
}

for(x in list(c("", ""), c("nco", ""))) {
  for(allow_zerolength in false_true) {
    for(allow_NA in false_true) {
      expect_warning(
        expect_false(
          is_character(x = x, allow_empty = TRUE,
                       allow_zerolength = allow_zerolength,
                       allow_NA = allow_NA)),
        pattern = paste0("has length '2' instead of ",
                         if(allow_zerolength) {"'0' or "}, "'1'"),
        strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(
          is_character(x = x, allow_empty = FALSE,
                       allow_zerolength = allow_zerolength,
                       allow_NA = allow_NA)),
        pattern = "contains empty characters while 'allow_empty' is 'FALSE'",
        strict = TRUE, fixed = TRUE)
    }
  }
}

for(allow_empty in false_true) {
  expect_warning(
    expect_false(
      is_character(x = c(NA_character_, NA_character_),
                   allow_empty = allow_empty,
                   allow_zerolength = TRUE,
                   allow_NA = TRUE)
    ),
    pattern = "has length '2' instead of '0' or '1'",
    strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(
      is_character(x = c(NA_character_, NA_character_),
                   allow_empty = allow_empty,
                   allow_zerolength = TRUE,
                   allow_NA = FALSE)),
    pattern = warn_NA, strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(
      is_character(x = c(NA_character_, NA_character_),
                   allow_empty = allow_empty,
                   allow_zerolength = FALSE,
                   allow_NA = TRUE)),
    pattern = "has length '2' instead of '1'",
    strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(
      is_character(x = c(NA_character_, NA_character_),
                   allow_empty = allow_empty,
                   allow_zerolength = FALSE,
                   allow_NA = FALSE)),
    pattern = warn_NA, strict = TRUE, fixed = TRUE)
}

# x for which return of all_characters() is equal to argument 'allow_empty'
for(x in list("", c("nco", ""), c("", ""))) {
  for(allow_zerolength in false_true) {
    for(allow_NA in false_true) {
      expect_true(
        all_characters(x = x, allow_empty = TRUE,
                       allow_zerolength = allow_zerolength, allow_NA = allow_NA))
      expect_warning(
        expect_false(
          all_characters(x = x, allow_empty = FALSE,
                         allow_zerolength = allow_zerolength, allow_NA = allow_NA)),
        pattern = "contains empty characters while 'allow_empty' is 'FALSE'",
        strict = TRUE, fixed = TRUE)
    }
  }
}

# x for which return of is_character() is equal to argument 'allow_empty'
for(allow_zerolength in false_true) {
  for(allow_NA in false_true) {
    expect_true(
      is_character(x = "", allow_empty = TRUE,
                   allow_zerolength = allow_zerolength, allow_NA = allow_NA))
    expect_warning(
      expect_false(
        is_character(x = "", allow_empty = FALSE,
                     allow_zerolength = allow_zerolength, allow_NA = allow_NA)),
      pattern = "contains empty characters while 'allow_empty' is 'FALSE'",
      strict = TRUE, fixed = TRUE)
  }
}

# x for which return of all_characters() and is_character() is equal to argument
# 'allow_zerolength'
for(allow_empty in false_true) {
  for(allow_NA in false_true) {
    expect_true(
      all_characters(x = character(0), allow_empty = allow_empty,
                     allow_zerolength = TRUE, allow_NA = allow_NA))
    expect_true(
      is_character(x = character(0), allow_empty = allow_empty,
                   allow_zerolength = TRUE, allow_NA = allow_NA))

    expect_warning(
      expect_false(
        all_characters(x = character(0), allow_empty = allow_empty,
                       allow_zerolength = FALSE, allow_NA = allow_NA)),
      pattern = "has length '0' while 'allow_zerolength' is 'FALSE'",
      strict = TRUE, fixed = TRUE)
    expect_warning(
      expect_false(
        is_character(x = character(0), allow_empty = allow_empty,
                     allow_zerolength = FALSE, allow_NA = allow_NA)),
      pattern = "has length '0' while 'allow_zerolength' is 'FALSE'",
      strict = TRUE, fixed = TRUE)
  }
}

# x for which return of all_characters() is equal to argument 'allow_NA'
for(x in list(NA_character_, c(NA_character_, NA_character_),
              c("nco", NA_character_, "ibf"))) {
  for(allow_empty in false_true) {
    for(allow_zerolength in false_true) {
      expect_true(
        all_characters(x = x, allow_empty = allow_empty,
                       allow_zerolength = allow_zerolength, allow_NA = TRUE))
      expect_warning(
        expect_false(
          all_characters(x = x, allow_empty = allow_empty,
                         allow_zerolength = allow_zerolength, allow_NA = FALSE)),
        pattern = warn_NA, strict = TRUE, fixed = TRUE)
    }
  }
}

# x for which return of is_character() is equal to argument 'allow_NA'
for(allow_empty in false_true) {
  for(allow_zerolength in false_true) {
    expect_true(
      is_character(x = NA_character_, allow_empty = allow_empty,
                   allow_zerolength = allow_zerolength, allow_NA = TRUE))
    expect_warning(
      expect_false(
        is_character(x = NA_character_, allow_empty = allow_empty,
                     allow_zerolength = allow_zerolength, allow_NA = FALSE)),
      pattern = warn_NA, strict = TRUE, fixed = TRUE)
  }
}

##### respect 'call' #####
expect_silent(expect_false(all_characters(x = 3, call = NULL)))
expect_silent(expect_false(is_character(x = 3, call = NULL)))

##### Erroneous arguments #####
expect_warning(
  expect_error(
    all_characters(x = c("nco", "ibf"), allow_empty = NA),
    pattern = "is_logical(allow_empty", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_characters(x = c("nco", "ibf"), allow_zerolength = NA),
    pattern = "is_logical(allow_zerolength", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_characters(x = c("nco", "ibf"), allow_NA = NA),
    pattern = "is_logical(allow_NA", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_character(x = "nco", allow_empty = NA),
    pattern = "is_logical(allow_empty", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_character(x = "nco", allow_zerolength = NA),
    pattern = "is_logical(allow_zerolength", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_character(x = "nco", allow_NA = NA),
    pattern = "is_logical(allow_NA", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)


#### Remove objects used in tests ####
rm(allow_empty, allow_NA, allow_zerolength, false_true, warn_NA, x)
