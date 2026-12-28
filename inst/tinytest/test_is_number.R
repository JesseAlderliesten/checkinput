#### Create objects to use in tests ####
false_true <- list(FALSE, TRUE)
warn_character <- "has type 'character' instead of 'numeric'"
warn_complex <- "has type 'complex' instead of 'numeric'"
warn_dim <- "has dimensions (1, 1) instead of 'NULL'"
warn_double <- "has type 'double' instead of 'logical'"
warn_list <- "has type 'list' instead of 'numeric'"
warn_logical <- "has type 'logical' instead of 'numeric'"
warn_NA <- "contains 'NA' while 'allow_NA' is 'FALSE'"
warn_NaN <- "contains 'NaN' while 'allow_NaN' is 'FALSE'"
warn_NULL <- "has type 'NULL' instead of 'numeric'"
warn_zerolength <- "has length '0' while 'allow_zerolength' is 'FALSE'"


#### Test section 'Programming note' ####
expect_identical(mode(3.2), "numeric")
expect_identical(mode(3L), "numeric")
expect_inherits(3.2, "numeric")
expect_inherits(3L, "integer")


#### Test the examples ####
expect_true(is_number(x = 1, warn = TRUE))
expect_true(is_number(x = 3.14, warn = TRUE))
expect_true(is_number(x = Inf, warn = TRUE))
expect_warning(
  expect_false(is_number(x = c(1, 2), warn = TRUE)),
  pattern = "has length '2' instead of '1'",
  strict = TRUE, fixed = TRUE)
expect_true(all_numbers(x = c(1, 2), warn = TRUE))
expect_warning(
  expect_false(is_number(x = "a", warn = TRUE)),
  pattern = warn_character, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_number(x = numeric(0), allow_zerolength = FALSE, warn = TRUE)),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
expect_true(is_number(x = numeric(0), allow_zerolength = TRUE, warn = TRUE))

expect_warning(
  expect_false(is_number(x = NA_real_, allow_NA = FALSE, warn = TRUE)),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_true(is_number(x = NA_real_, allow_NA = TRUE, warn = TRUE))
expect_warning(
  expect_false(is_number(x = NA_character_, allow_NA = TRUE, warn = TRUE)),
  pattern = warn_character, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_false(is_number(x = NaN, allow_NA = TRUE, allow_NaN = FALSE,
                         warn = TRUE)),
  pattern = warn_NaN, strict = TRUE, fixed = TRUE)
expect_true(is_number(x = NaN, allow_NA = FALSE, allow_NaN = TRUE, warn = TRUE))
expect_warning(
  expect_false(all_numbers(x = matrix(2), warn = TRUE)),
  pattern = warn_dim, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_numbers(x = data.frame(2), warn = TRUE)),
  pattern = warn_list, strict = TRUE, fixed = TRUE)

expect_true(is_nonnegative(x = 3, warn = TRUE))
expect_true(is_nonnegative(x = 0, warn = TRUE))
expect_true(all_nonnegative(x = c(3, 0), warn = TRUE))
expect_true(all_nonnegative(x = numeric(0), allow_zerolength = TRUE,
                            warn = TRUE))

expect_true(is_positive(x = 3, warn = TRUE))
expect_warning(
  expect_false(is_positive(x = 0, warn = TRUE)),
  pattern = "contains non-positive numbers",
  strict = TRUE, fixed = TRUE)


#### Tests ####
##### allow_zerolength #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(x in list(numeric(0), integer(0))) {
      expect_true(is_number(x = x, allow_zerolength = TRUE,
                            allow_NA = allow_NA, allow_NaN = allow_NaN,
                            warn = TRUE))
      expect_true(is_positive(x = x, allow_zerolength = TRUE,
                              allow_NA = allow_NA, allow_NaN = allow_NaN,
                              warn = TRUE))
      expect_true(is_nonnegative(x = x, allow_zerolength = TRUE,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE))
      expect_true(all_nonnegative(x = x, allow_zerolength = TRUE,
                                  allow_NA = allow_NA, allow_NaN = allow_NaN,
                                  warn = TRUE))
      expect_true(all_numbers(x = x, allow_zerolength = TRUE,
                              allow_NA = allow_NA, allow_NaN = allow_NaN,
                              warn = TRUE))

      expect_warning(
        expect_false(is_number(x = x, allow_zerolength = FALSE,
                               allow_NA = allow_NA, allow_NaN = allow_NaN,
                               warn = TRUE)),
        pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(is_positive(x = x, allow_zerolength = FALSE,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE)),
        pattern = warn_zerolength, strict = TRUE, fixed = TRUE)

      expect_warning(
        expect_false(is_nonnegative(x = x, allow_zerolength = FALSE,
                                    allow_NA = allow_NA, allow_NaN = allow_NaN,
                                    warn = TRUE)),
        pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(all_nonnegative(x = x, allow_zerolength = FALSE,
                                     allow_NA = allow_NA, allow_NaN = allow_NaN,
                                     warn = TRUE)),
        pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(all_numbers(x = x, allow_zerolength = FALSE,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE)),
        pattern = warn_zerolength, strict = TRUE, fixed = TRUE)
    }
  }
}

##### allow_NA #####
for(allow_NaN in false_true) {
  for(allow_zerolength in false_true) {
    for(x in list(NA_real_, NA_integer_)) {
      expect_warning(
        expect_false(is_number(x = x, allow_zerolength = allow_zerolength,
                               allow_NA = FALSE, allow_NaN = allow_NaN,
                               warn = TRUE)),
        pattern = warn_NA, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(is_positive(x = x, allow_zerolength = allow_zerolength,
                                 allow_NA = FALSE, allow_NaN = allow_NaN,
                                 warn = TRUE)),
        pattern = warn_NA, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(is_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                    allow_NA = FALSE, allow_NaN = allow_NaN,
                                    warn = TRUE)),
        pattern = warn_NA, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(all_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                     allow_NA = FALSE, allow_NaN = allow_NaN,
                                     warn = TRUE)),
        pattern = warn_NA, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(all_numbers(x = x, allow_zerolength = allow_zerolength,
                                 allow_NA = FALSE, allow_NaN = allow_NaN,
                                 warn = TRUE)),
        pattern = warn_NA, strict = TRUE, fixed = TRUE)

      expect_true(is_number(x = x, allow_zerolength = allow_zerolength,
                            allow_NA = TRUE, allow_NaN = allow_NaN, warn = TRUE))
      expect_true(is_positive(x = x, allow_zerolength = allow_zerolength,
                              allow_NA = TRUE, allow_NaN = allow_NaN,
                              warn = TRUE))
      expect_true(is_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                 allow_NA = TRUE, allow_NaN = allow_NaN, warn = TRUE))
      expect_true(all_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                  allow_NA = TRUE, allow_NaN = allow_NaN, warn = TRUE))
      expect_true(all_numbers(x = x, allow_zerolength = allow_zerolength,
                              allow_NA = TRUE, allow_NaN = allow_NaN, warn = TRUE))
    }
  }
}

##### allow_NaN #####
for(allow_NA in false_true) {
  for(allow_zerolength in false_true) {
    expect_warning(
      expect_false(
        is_number(x = NaN, allow_zerolength = allow_zerolength,
                  allow_NA = allow_NA, allow_NaN = FALSE, warn = TRUE)
      ),
      pattern = warn_NaN, strict = TRUE, fixed = TRUE)
    expect_warning(
      expect_false(
        is_positive(x = NaN, allow_zerolength = allow_zerolength,
                    allow_NA = allow_NA, allow_NaN = FALSE, warn = TRUE)
      ),
      pattern = warn_NaN, strict = TRUE, fixed = TRUE)
    expect_warning(
      expect_false(
        is_nonnegative(x = NaN, allow_zerolength = allow_zerolength,
                       allow_NA = allow_NA, allow_NaN = FALSE, warn = TRUE)
      ),
      pattern = warn_NaN, strict = TRUE, fixed = TRUE)
    expect_warning(
      expect_false(
        all_nonnegative(x = NaN, allow_zerolength = allow_zerolength,
                        allow_NA = allow_NA, allow_NaN = FALSE, warn = TRUE)
      ),
      pattern = warn_NaN, strict = TRUE, fixed = TRUE)
    expect_warning(
      expect_false(
        all_nonnegative(x = c(NaN, NaN), allow_zerolength = allow_zerolength,
                        allow_NA = allow_NA, allow_NaN = FALSE, warn = TRUE)
      ),
      pattern = warn_NaN, strict = TRUE, fixed = TRUE)
    expect_warning(
      expect_false(
        all_numbers(x = NaN, allow_zerolength = allow_zerolength,
                    allow_NA = allow_NA, allow_NaN = FALSE, warn = TRUE)
      ),
      pattern = warn_NaN, strict = TRUE, fixed = TRUE)
    expect_warning(
      expect_false(
        all_numbers(x = c(NaN, NaN), allow_zerolength = allow_zerolength,
                    allow_NA = allow_NA, allow_NaN = FALSE, warn = TRUE)
      ),
      pattern = warn_NaN, strict = TRUE, fixed = TRUE)

    expect_true(
      is_number(x = NaN, allow_zerolength = allow_zerolength,
                allow_NA = allow_NA, allow_NaN = TRUE, warn = TRUE))
    expect_true(
      is_positive(x = NaN, allow_zerolength = allow_zerolength,
                  allow_NA = allow_NA, allow_NaN = TRUE, warn = TRUE))
    expect_true(
      is_nonnegative(x = NaN, allow_zerolength = allow_zerolength,
                     allow_NA = allow_NA, allow_NaN = TRUE, warn = TRUE))
    expect_true(
      all_nonnegative(x = NaN, allow_zerolength = allow_zerolength,
                      allow_NA = allow_NA, allow_NaN = TRUE, warn = TRUE))
    expect_true(
      all_nonnegative(x = c(NaN, NaN), allow_zerolength = allow_zerolength,
                      allow_NA = allow_NA, allow_NaN = TRUE, warn = TRUE))
    expect_true(
      all_numbers(x = NaN, allow_zerolength = allow_zerolength,
                  allow_NA = allow_NA, allow_NaN = TRUE, warn = TRUE))
    expect_true(
      all_numbers(x = c(NaN, NaN), allow_zerolength = allow_zerolength,
                  allow_NA = allow_NA, allow_NaN = TRUE, warn = TRUE))
  }
}

##### warn #####
expect_silent(expect_false(is_number(x = "a", warn = FALSE)))
expect_silent(expect_false(is_positive(x = "a", warn = FALSE)))
expect_silent(expect_false(is_nonnegative(x = "a", warn = FALSE)))
expect_silent(expect_false(all_nonnegative(x = "a", warn = FALSE)))
expect_silent(expect_false(all_numbers(x = "a", warn = FALSE)))

##### NULL #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      expect_warning(
        expect_false(is_number(x = NULL, allow_zerolength = allow_zerolength,
                               allow_NA = allow_NA, allow_NaN = allow_NaN,
                               warn = TRUE)),
        pattern = warn_NULL, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(is_positive(x = NULL, allow_zerolength = allow_zerolength,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE)),
        pattern = warn_NULL, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(is_nonnegative(x = NULL, allow_zerolength = allow_zerolength,
                                    allow_NA = allow_NA, allow_NaN = allow_NaN,
                                    warn = TRUE)),
        pattern = warn_NULL, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(all_nonnegative(x = NULL, allow_zerolength = allow_zerolength,
                                     allow_NA = allow_NA, allow_NaN = allow_NaN,
                                     warn = TRUE)),
        pattern = warn_NULL, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(all_numbers(x = NULL, allow_zerolength = allow_zerolength,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE)),
        pattern = warn_NULL, strict = TRUE, fixed = TRUE)
    }
  }
}

##### logical #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(FALSE, TRUE, NA, logical(0))) {
        expect_warning(
          expect_false(is_number(x = x, allow_zerolength = allow_zerolength,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE)),
          pattern = warn_logical, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(is_positive(x = x, allow_zerolength = allow_zerolength,
                                   allow_NA = allow_NA, allow_NaN = allow_NaN,
                                   warn = TRUE)),
          pattern = warn_logical, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(is_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                      allow_NA = allow_NA, allow_NaN = allow_NaN,
                                      warn = TRUE)),
          pattern = warn_logical, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(all_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                       allow_NA = allow_NA, allow_NaN = allow_NaN,
                                       warn = TRUE)),
          pattern = warn_logical, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(all_numbers(x = x, allow_zerolength = allow_zerolength,
                                   allow_NA = allow_NA, allow_NaN = allow_NaN,
                                   warn = TRUE)),
          pattern = warn_logical, strict = TRUE, fixed = TRUE)
      }
    }
  }
}

##### NA_complex_ #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      expect_warning(
        expect_false(is_number(x = NA_complex_, allow_zerolength = allow_zerolength,
                               allow_NA = allow_NA, allow_NaN = allow_NaN,
                               warn = TRUE)),
        pattern = warn_complex, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(is_positive(x = NA_complex_, allow_zerolength = allow_zerolength,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE)),
        pattern = warn_complex, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(is_nonnegative(x = NA_complex_, allow_zerolength = allow_zerolength,
                                    allow_NA = allow_NA, allow_NaN = allow_NaN,
                                    warn = TRUE)),
        pattern = warn_complex, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(all_nonnegative(x = NA_complex_, allow_zerolength = allow_zerolength,
                                     allow_NA = allow_NA, allow_NaN = allow_NaN,
                                     warn = TRUE)),
        pattern = warn_complex, strict = TRUE, fixed = TRUE)
      expect_warning(
        expect_false(all_numbers(x = NA_complex_, allow_zerolength = allow_zerolength,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE)),
        pattern = warn_complex, strict = TRUE, fixed = TRUE)
    }
  }
}

##### character #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list("", "nco", character(0), NA_character_)) {
        expect_warning(
          expect_false(is_number(x = x, allow_zerolength = allow_zerolength,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE)),
          pattern = warn_character, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(is_positive(x = x, allow_zerolength = allow_zerolength,
                                   allow_NA = allow_NA, allow_NaN = allow_NaN,
                                   warn = TRUE)),
          pattern = warn_character, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(is_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                      allow_NA = allow_NA, allow_NaN = allow_NaN,
                                      warn = TRUE)),
          pattern = warn_character, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(all_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                       allow_NA = allow_NA, allow_NaN = allow_NaN,
                                       warn = TRUE)),
          pattern = warn_character, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(all_numbers(x = x, allow_zerolength = allow_zerolength,
                                   allow_NA = allow_NA, allow_NaN = allow_NaN,
                                   warn = TRUE)),
          pattern = warn_character, strict = TRUE, fixed = TRUE)
      }
    }
  }
}

##### list #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(data.frame(a = 314), list(314), list())) {
        expect_warning(
          expect_false(is_number(x = x, allow_zerolength = allow_zerolength,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE)),
          pattern = warn_list, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(is_positive(x = x, allow_zerolength = allow_zerolength,
                                   allow_NA = allow_NA, allow_NaN = allow_NaN,
                                   warn = TRUE)),
          pattern = warn_list, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(is_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                      allow_NA = allow_NA, allow_NaN = allow_NaN,
                                      warn = TRUE)),
          pattern = warn_list, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(all_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                       allow_NA = allow_NA, allow_NaN = allow_NaN,
                                       warn = TRUE)),
          pattern = warn_list, strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(all_numbers(x = x, allow_zerolength = allow_zerolength,
                                   allow_NA = allow_NA, allow_NaN = allow_NaN,
                                   warn = TRUE)),
          pattern = warn_list, strict = TRUE, fixed = TRUE)
      }
    }
  }
}

##### matrix #####
expect_warning(
  expect_false(is_number(x = matrix(314), allow_zerolength = allow_zerolength,
                         allow_NA = allow_NA, allow_NaN = allow_NaN,
                         warn = TRUE)),
  pattern = warn_dim, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_positive(x = matrix(314), allow_zerolength = allow_zerolength,
                           allow_NA = allow_NA, allow_NaN = allow_NaN,
                           warn = TRUE)),
  pattern = warn_dim, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(is_nonnegative(x = matrix(314), allow_zerolength = allow_zerolength,
                              allow_NA = allow_NA, allow_NaN = allow_NaN,
                              warn = TRUE)),
  pattern = warn_dim, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_nonnegative(x = matrix(314), allow_zerolength = allow_zerolength,
                               allow_NA = allow_NA, allow_NaN = allow_NaN,
                               warn = TRUE)),
  pattern = warn_dim, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_false(all_numbers(x = matrix(314), allow_zerolength = allow_zerolength,
                           allow_NA = allow_NA, allow_NaN = allow_NaN,
                           warn = TRUE)),
  pattern = warn_dim, strict = TRUE, fixed = TRUE)

##### non-scalar #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(c(0, 0), c(314, 314), c(Inf, Inf), c(NA_real_, NA_real_),
                    c(NA_integer_, NA_integer_), c(NaN, NaN), c(NaN, NA_real_))) {
        expect_warning(
          expect_false(is_number(x = x, allow_zerolength = allow_zerolength,
                                 allow_NA = allow_NA, allow_NaN = allow_NaN,
                                 warn = TRUE)),
          pattern = paste0("has length '2' instead of ",
                           if(allow_zerolength) {"'0' or "}, "'1'"),
          strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(is_positive(x = x, allow_zerolength = allow_zerolength,
                                   allow_NA = allow_NA, allow_NaN = allow_NaN,
                                   warn = TRUE)),
          pattern = paste0("has length '2' instead of ",
                           if(allow_zerolength) {"'0' or "}, "'1'"),
          strict = TRUE, fixed = TRUE)
        expect_warning(
          expect_false(is_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                      allow_NA = allow_NA, allow_NaN = allow_NaN,
                                      warn = TRUE)),
          pattern = paste0("has length '2' instead of ",
                           if(allow_zerolength) {"'0' or "}, "'1'"),
          strict = TRUE, fixed = TRUE)
      }
    }
  }
}

##### is_number #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(-Inf, -314, 0, 314, Inf)) {
        expect_true(is_number(x = x, allow_zerolength = allow_zerolength,
                              allow_NA = allow_NA, allow_NaN = allow_NaN,
                              warn = TRUE))
      }
    }
  }
}

##### is_positive #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(314, Inf)) {
        expect_true(is_positive(x = x, allow_zerolength = allow_zerolength,
                                allow_NA = allow_NA, allow_NaN = allow_NaN,
                                warn = TRUE))
      }
    }
  }
}

for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(-Inf, -314, 0)) {
        expect_warning(
          expect_false(is_positive(x = x, allow_zerolength = allow_zerolength,
                                   allow_NA = allow_NA, allow_NaN = allow_NaN,
                                   warn = TRUE)),
          pattern = "contains non-positive numbers",
          strict = TRUE, fixed = TRUE)
      }
    }
  }
}

##### is_nonnegative #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(0, 314, Inf)) {
        expect_true(is_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                   allow_NA = allow_NA, allow_NaN = allow_NaN,
                                   warn = TRUE))
      }
    }
  }
}

for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(-Inf, -314)) {
        expect_warning(
          expect_false(is_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                      allow_NA = allow_NA, allow_NaN = allow_NaN,
                                      warn = TRUE)),
          pattern = "contains negative numbers",
          strict = TRUE, fixed = TRUE)
      }
    }
  }
}

##### all_nonnegative #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(0, 314, Inf, c(0, 0), c(314, 314), c(Inf, Inf))) {
        expect_true(all_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                    allow_NA = allow_NA, allow_NaN = allow_NaN,
                                    warn = TRUE))
      }
    }
  }
}

for(allow_zerolength in false_true) {
  expect_warning(
    expect_false(all_nonnegative(x = c(NaN, NA_real_),
                                 allow_zerolength = allow_zerolength,
                                 allow_NA = FALSE, allow_NaN = FALSE,
                                 warn = TRUE)),
    pattern = warn_NA, strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(all_nonnegative(x = c(NaN, NA_real_),
                                 allow_zerolength = allow_zerolength,
                                 allow_NA = FALSE, allow_NaN = FALSE,
                                 warn = TRUE)),
    pattern = warn_NaN, strict = TRUE, fixed = TRUE)

  expect_warning(
    expect_false(all_nonnegative(x = c(NaN, NA_real_),
                                 allow_zerolength = allow_zerolength,
                                 allow_NA = FALSE, allow_NaN = TRUE,
                                 warn = TRUE)),
    pattern = warn_NA, strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(all_nonnegative(x = c(NaN, NA_real_),
                                 allow_zerolength = allow_zerolength,
                                 allow_NA = TRUE, allow_NaN = FALSE,
                                 warn = TRUE)),
    pattern = warn_NaN, strict = TRUE, fixed = TRUE)

  expect_true(all_nonnegative(x = c(NaN, NA_real_),
                              allow_zerolength = allow_zerolength,
                              allow_NA = TRUE, allow_NaN = TRUE, warn = TRUE))
}

for(allow_NaN in false_true) {
  for(allow_zerolength in false_true) {
    expect_warning(
      expect_false(all_nonnegative(x = c(NA_real_, NA_real_),
                                   allow_zerolength = allow_zerolength,
                                   allow_NA = FALSE, allow_NaN = allow_NaN,
                                   warn = TRUE)),
      pattern = warn_NA, strict = TRUE, fixed = TRUE)
    expect_true(all_nonnegative(x = c(NA_real_, NA_real_),
                                allow_zerolength = allow_zerolength,
                                allow_NA = TRUE, allow_NaN = allow_NaN,
                                warn = TRUE))
    expect_warning(
      expect_false(all_nonnegative(x = c(NA_integer_, NA_integer_),
                                   allow_zerolength = allow_zerolength,
                                   allow_NA = FALSE, allow_NaN = allow_NaN,
                                   warn = TRUE)),
      pattern = warn_NA, strict = TRUE, fixed = TRUE)
    expect_true(all_nonnegative(x = c(NA_integer_, NA_integer_),
                                allow_zerolength = allow_zerolength,
                                allow_NA = TRUE, allow_NaN = allow_NaN,
                                warn = TRUE))
  }
}

for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(-Inf, -314, c(-314, -314), c(-Inf, Inf))) {
        expect_warning(
          expect_false(all_nonnegative(x = x, allow_zerolength = allow_zerolength,
                                       allow_NA = allow_NA, allow_NaN = allow_NaN,
                                       warn = TRUE)),
          pattern = "contains negative numbers", strict = TRUE, fixed = TRUE)

      }
    }
  }
}

##### all_numbers #####
for(allow_NaN in false_true) {
  for(allow_NA in false_true) {
    for(allow_zerolength in false_true) {
      for(x in list(-Inf, -314, 0, 314, Inf, c(-314, -314), c(0, 0),
                    c(314, 314), c(Inf, Inf), c(-Inf, Inf))) {
        expect_true(
          all_numbers(x = x, allow_zerolength = allow_zerolength,
                      allow_NA = allow_NA, allow_NaN = allow_NaN, warn = TRUE))
      }
    }
  }
}

for(allow_zerolength in false_true) {
  expect_warning(
    expect_false(
      all_numbers(x = c(NaN, NA_real_), allow_zerolength = allow_zerolength,
                  allow_NA = FALSE, allow_NaN = FALSE, warn = TRUE)
    ),
    pattern = warn_NA, strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(
      all_numbers(x = c(NaN, NA_real_), allow_zerolength = allow_zerolength,
                  allow_NA = FALSE, allow_NaN = FALSE, warn = TRUE)
    ),
    pattern = warn_NaN, strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(
      all_numbers(x = c(NaN, NA_real_), allow_zerolength = allow_zerolength,
                  allow_NA = FALSE, allow_NaN = TRUE, warn = TRUE)
    ),
    pattern = warn_NA, strict = TRUE, fixed = TRUE)
  expect_warning(
    expect_false(
      all_numbers(x = c(NaN, NA_real_), allow_zerolength = allow_zerolength,
                  allow_NA = TRUE, allow_NaN = FALSE, warn = TRUE)
    ),
    pattern = warn_NaN, strict = TRUE, fixed = TRUE)
  expect_true(
    all_numbers(x = c(NaN, NA_real_), allow_zerolength = allow_zerolength,
                allow_NA = TRUE, allow_NaN = TRUE, warn = TRUE)
  )
}

for(allow_NaN in false_true) {
  for(allow_zerolength in false_true) {
    expect_warning(
      expect_false(
        all_numbers(x = c(NA_real_, NA_real_), allow_zerolength = allow_zerolength,
                    allow_NA = FALSE, allow_NaN = allow_NaN, warn = TRUE)
      ),
      pattern = warn_NA, strict = TRUE, fixed = TRUE)
    expect_true(
      all_numbers(x = c(NA_real_, NA_real_), allow_zerolength = allow_zerolength,
                  allow_NA = TRUE, allow_NaN = allow_NaN, warn = TRUE)
    )
    expect_warning(
      expect_false(
        all_numbers(x = c(NA_integer_, NA_integer_), allow_zerolength = allow_zerolength,
                    allow_NA = FALSE, allow_NaN = allow_NaN, warn = TRUE)
      ),
      pattern = warn_NA, strict = TRUE, fixed = TRUE)
    expect_true(
      all_numbers(x = c(NA_integer_, NA_integer_), allow_zerolength = allow_zerolength,
                  allow_NA = TRUE, allow_NaN = allow_NaN, warn = TRUE)
    )
  }
}

##### Erroneous arguments #####
expect_warning(
  expect_error(
    is_number(x = 3, allow_zerolength = 1, warn = TRUE),
    pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_number(x = 3, allow_zerolength = NA, warn = TRUE),
    pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_number(x = 3, allow_zerolength = logical(0), warn = TRUE),
    pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_number(x = 3, allow_NA = 1, warn = TRUE),
    pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_number(x = 3, allow_NA = NA, warn = TRUE),
    pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_number(x = 3, allow_NA = logical(0), warn = TRUE),
    pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_number(x = 3, allow_NaN = 1, warn = TRUE),
    pattern = "is_logical(allow_NaN) is not TRUE", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_number(x = 3, allow_NaN = NA, warn = TRUE),
    pattern = "is_logical(allow_NaN) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_number(x = 3, allow_NaN = logical(0), warn = TRUE),
    pattern = "is_logical(allow_NaN) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    is_number(x = 3, warn = 1),
    pattern = "is_logical(warn) is not TRUE", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_number(x = 3, warn = NA),
    pattern = "is_logical(warn) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    is_number(x = 3, warn = logical(0)),
    pattern = "is_logical(warn) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    all_numbers(x = 3, allow_zerolength = 1, warn = TRUE),
    pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_numbers(x = 3, allow_zerolength = NA, warn = TRUE),
    pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_numbers(x = 3, allow_zerolength = logical(0), warn = TRUE),
    pattern = "is_logical(allow_zerolength) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    all_numbers(x = 3, allow_NA = 1, warn = TRUE),
    pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_numbers(x = 3, allow_NA = NA, warn = TRUE),
    pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_numbers(x = 3, allow_NA = logical(0), warn = TRUE),
    pattern = "is_logical(allow_NA) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    all_numbers(x = 3, allow_NaN = 1, warn = TRUE),
    pattern = "is_logical(allow_NaN) is not TRUE", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_numbers(x = 3, allow_NaN = NA, warn = TRUE),
    pattern = "is_logical(allow_NaN) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_numbers(x = 3, allow_NaN = logical(0), warn = TRUE),
    pattern = "is_logical(allow_NaN) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)

expect_warning(
  expect_error(
    all_numbers(x = 3, warn = 1),
    pattern = "is_logical(warn) is not TRUE", fixed = TRUE),
  pattern = warn_double, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_numbers(x = 3, warn = NA),
    pattern = "is_logical(warn) is not TRUE", fixed = TRUE),
  pattern = warn_NA, strict = TRUE, fixed = TRUE)
expect_warning(
  expect_error(
    all_numbers(x = 3, warn = logical(0)),
    pattern = "is_logical(warn) is not TRUE", fixed = TRUE),
  pattern = warn_zerolength, strict = TRUE, fixed = TRUE)


#### Remove objects used in tests ####
rm(allow_NA, allow_NaN, allow_zerolength, false_true, warn_character,
   warn_complex, warn_dim, warn_double, warn_list, warn_logical, warn_NA,
   warn_NaN, warn_NULL, warn_zerolength, x)
