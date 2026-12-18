#### Create objects to use in tests ####
x <- c(a = 3, b = NA)
x_list <- list(n = c(a = 3L, y = NA_integer_),
               o = c(b = NA_real_, z = 14),
               c("c", NA_character_))
x_df <- data.frame(n = c(3L, NA_integer_),
                   o = c(NA_real_, 14),
                   c("c", NA_character_),
                   row.names = LETTERS[1:2], fix.empty.names = FALSE)
x_matrix <- matrix(data = c(1:12), nrow = 3,
                   dimnames = list(letters[1:3], LETTERS[1:4]))
x_factor_char <- factor(c("a", "b", NA_character_, "b"))
x_factor_char2 <- factor(c("a", "b", "", NA_character_, "b"))
x_factor_logical <- factor(c(TRUE, FALSE, NA, TRUE))
x_factor_num <- as.factor(c(1, 2, 3, 3, 2))


#### Test the examples ####
expect_identical(
  format_to_print(x),
  noquote(c("a: 3", "b: NA_real_"))
)
expect_identical(
  format_to_print(x, sep = " = "),
  noquote(c("a = 3", "b = NA_real_"))
)
expect_identical(
  format_to_print(x, use_names = FALSE),
  noquote(c("3", "NA_real_"))
)

expect_message(
  message(format_to_print(NULL)),
  pattern = "NULL", strict = TRUE, fixed = TRUE)
# Checking for patter "" does NOT work because that matches any message
expect_message(
  message(NULL),
  pattern = "^[[:space:]?]$", strict = TRUE)
expect_message(
  message(format_to_print(logical(0))),
  pattern = "logical(0)", strict = TRUE, fixed = TRUE)
expect_message(
  message(logical(0)),
  pattern = "^[[:space:]?]$", strict = TRUE)
expect_identical(format_to_print(""), noquote("\"\""))
expect_message(
  message(""),
  pattern = "^[[:space:]?]$", strict = TRUE)
expect_identical(format_to_print(NA), noquote("NA"))
expect_message(
  message(NA),
  pattern = "^NA[[:space:]?]$", strict = TRUE)
expect_identical(format_to_print(NA_real_), noquote("NA_real_"))
expect_message(
  message(NA_real_),
  pattern = "^NA[[:space:]?]$", strict = TRUE)

expect_message(
  message(format_to_print(x_list, sep = "~")),
  pattern = paste0("n = c(\"a~3\", \"y~NA_integer_\")",
                   "o = c(\"b~NA_real_\", \"z~14\")",
                   " = c(\"c\", \"NA_character_\")"),
  strict = TRUE, fixed = TRUE
)

expect_message(
  message(format_to_print(x_df, sep = "~")),
  pattern = paste0("n = c(\"3\", \"NA_integer_\")",
                   "o = c(\"NA_real_\", \"14\")",
                   " = c(\"c\", \"NA_character_\")"),
  strict = TRUE, fixed = TRUE
)

expect_message(
  message(format_to_print(as.matrix(x_df), sep = "~")),
  pattern = paste0("n = c(\"A~ 3\", \"B~NA_character_\")",
                   "o = c(\"A~NA_character_\", \"B~14\")",
                   " = c(\"A~c\", \"B~NA_character_\")"),
  strict = TRUE, fixed = TRUE
)

expect_identical(
  format_to_print(x_factor_char),
  noquote(c("a", "b", "NA_character_", "b"))
)
expect_identical(
  format_to_print(addNA(x_factor_char)),
  noquote(c("a", "b", "NA_character_", "b"))
)
expect_identical(
  format_to_print(x_factor_logical),
  noquote(c("TRUE", "FALSE", "NA_character_", "TRUE"))
)
expect_identical(
  format_to_print(addNA(x_factor_logical)),
  noquote(c("TRUE", "FALSE", "NA_character_", "TRUE"))
)


#### Tests ####
expect_identical(format_to_print(numeric(0)), noquote("numeric(0)"))
expect_identical(format_to_print(character(0)), noquote("character(0)"))
expect_identical(format_to_print(NA_integer_), noquote("NA_integer_"))
expect_identical(format_to_print(NA_character_), noquote("NA_character_"))

expect_identical(
  format_to_print(unname(x)),
  format_to_print(x, use_names = FALSE)
)
expect_identical(format_to_print(c(3L, NA)), noquote(c("3", "NA_integer_")))
expect_identical(format_to_print(c(3, NA)), noquote(c("3", "NA_real_")))

expect_identical(
  format_to_print(list(c(3L, 13L), c(NA, 14L), c("c", NA)), sep = ": "),
  noquote(c("c(3, 13)", "c(\"NA_integer_\", \"14\")", "c(\"c\", \"NA_character_\")"))
)

expect_identical(
  format_to_print(x_factor_char2),
  noquote(c("a", "b", "\"\"", "NA_character_", "b"))
)
expect_identical(
  format_to_print(addNA(x_factor_char2)),
  noquote(c("a", "b", "\"\"", "NA_character_", "b"))
)
expect_identical(
  format_to_print(x_factor_num),
  noquote(c("1", "2", "3", "3", "2"))
)

expect_identical(
  format_to_print(c(a = "a", b = "", c = "c")),
  noquote(c("a: a", "b: \"\"", "c: c"))
)

expect_identical(
  format_to_print(x_matrix),
  noquote(c("A = c(\"a: 1\", \"b: 2\", \"c: 3\")",
    "B = c(\"a: 4\", \"b: 5\", \"c: 6\")",
    "C = c(\"a: 7\", \"b: 8\", \"c: 9\")",
    "D = c(\"a: 10\", \"b: 11\", \"c: 12\")"))
)

expect_identical(
  format_to_print(unname(x_matrix)),
  noquote(c("1:3", "4:6", "7:9", "10:12"))
)
expect_identical(
  format_to_print(x_matrix, use_names = FALSE),
  noquote(c("1:3", "4:6", "7:9", "10:12"))
)

##### Arguments that should result in an error #####
expect_error(
  format_to_print(x, sep = c("a", "b")),
  pattern = "is_character(sep) is not TRUE", fixed = TRUE)

expect_error(
  format_to_print(x, sep = ""),
  pattern = "is_character(sep) is not TRUE", fixed = TRUE)

expect_error(
  format_to_print(x, sep = character(0)),
  pattern = "is_character(sep) is not TRUE", fixed = TRUE)

expect_error(
  format_to_print(c(3, 4), sep = 1),
  pattern = "is_character(sep) is not TRUE", fixed = TRUE)

expect_error(
  format_to_print(x, use_names = NA),
  pattern = "is_logical(use_names) is not TRUE", fixed = TRUE)

expect_error(
  format_to_print(x, use_names = 1),
  pattern = "is_logical(use_names) is not TRUE", fixed = TRUE)


#### Remove objects used in tests ####
rm(x, x_df, x_factor_char, x_factor_char2, x_factor_logical, x_factor_num,
   x_list, x_matrix)
