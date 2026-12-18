#### Create objects to use in tests ####
list_input <-  list("a", c("a", "b"), c("a", "b", "a"), c(3, 4))
list_output <- "'a', 'c(\"a\", \"b\")', 'c(\"a\", \"b\", \"a\")', 'c(3, 4)'"
list_unnamed_output <- list("'a'", "'a', 'b'", "'a', 'b', 'a'", "'3', '4'")
list_input_zerolength <- list(NULL, character(0), numeric(0), logical(0), "")
list_output_zerolength <- list("'NULL'", "'character(0)'", "'numeric(0)'",
                               "'logical(0)'", "'\"\"'")
x <- c(a = 3, b = NA)
x_df <- data.frame(a = c(3.14, 6.28), b = 1:2, row.names = LETTERS[1:2])
x_df_out <- "'a = c(3.14, 6.28)', 'b = 1:2'"
x_fact_ind <- c(4:6, 5L)
x_fact <- as.factor(letters[x_fact_ind])
x_fact_int <- as.factor(x_fact_ind)
x_fact_num <- as.factor(x_fact_ind / 16)
x_list <- list(a = c(A = 3.14, B = 6.28), b = c(C = 1L, D = 2L))


#### Test the examples ####
expect_identical(paste_quoted(x, collapse = ", "), "'a: 3', 'b: NA_real_'")
expect_identical(
  paste_quoted(x, sep = " = ", collapse = "\n"), "'a = 3'\n'b = NA_real_'"
)
expect_identical(paste_quoted(x, use_names = FALSE, collapse = ", "),
                 "'3', 'NA_real_'")

expect_identical(paste_quoted(NULL, collapse = ", "), "'NULL'")
expect_identical(paste_quoted(logical(0), collapse = ", "), "'logical(0)'")
expect_identical(paste_quoted(numeric(0), collapse = ", "), "'numeric(0)'")
expect_identical(paste_quoted(character(0), collapse = ", "), "'character(0)'")
expect_identical(paste_quoted(NA, collapse = ", "), "'NA'")
expect_identical(paste_quoted(NA_real_, collapse = ", "), "'NA_real_'")
expect_identical(paste_quoted(NA_character_, collapse = ", "), "'NA_character_'")

expect_message(
  message(paste_quoted(x_list, collapse = ">", sep = "~")),
  pattern = "'a = c(\"A~3.14\", \"B~6.28\")'>'b = c(\"C~1\", \"D~2\")'",
  strict = TRUE, fixed = TRUE
)

expect_message(
  message(paste_quoted(x_df, collapse = ">")),
  pattern = "'a = c(3.14, 6.28)'>'b = 1:2'",
  strict = TRUE, fixed = TRUE
)

expect_message(
  message(paste_quoted(as.matrix(x_df), collapse = ">", sep = "~")),
  pattern = "'a = c(\"A~3.14\", \"B~6.28\")'>'b = c(\"A~1\", \"B~2\")'",
  strict = TRUE, fixed = TRUE
)

#### Test other sections ####
# See also
expect_identical(toString(x), paste0(x, collapse = ", "))

# Note in the source code just before the return
collapse <- "h"
expect_identical(
  paste0(sQuote(x, q = FALSE), collapse = collapse),
  paste0("'", paste(x, collapse = paste0("'", collapse, "'")), "'")
)

#### Tests ####
expect_identical(
  paste_quoted(unname(x), collapse = ", "),
  paste_quoted(x, use_names = FALSE, collapse = ", ")
)
expect_identical(paste_quoted(c(3L, NA)), "'3', 'NA_integer_'")
expect_identical(paste_quoted(c(3, NA)), "'3', 'NA_real_'")

expect_identical(
  paste_quoted(x = list_input),
  "'a', 'c(\"a\", \"b\")', 'c(\"a\", \"b\", \"a\")', 'c(3, 4)'"
)

for(index in seq_along(list_input)) {
  expect_identical(
    paste_quoted(x = list_input[[index]], collapse = ", "),
    list_unnamed_output[[index]]
  )
  expect_identical(
    paste_quoted(x = factor(list_input[[index]], exclude = NULL), collapse = ", "),
    list_unnamed_output[[index]]
  )
}

expect_identical(paste_quoted(x = NA, collapse = ", "), "'NA'")
expect_identical(paste_quoted(x = NA_integer_, collapse = ", "), "'NA_integer_'")
expect_identical(paste_quoted(x = NA_real_, collapse = ", "), "'NA_real_'")
expect_identical(paste_quoted(x = NaN, collapse = ", "), "'NaN'")
expect_identical(
  paste_quoted(x = NA_character_, collapse = ", "), "'NA_character_'"
)
# Would prefer "'NA_character_'"?
expect_identical(
  paste_quoted(x = factor(NA, exclude = NULL), collapse = ", "),
  "'NA_character_'"
)
expect_identical(
  paste_quoted(x = factor(NA_character_, exclude = NULL), collapse = ", "),
  "'NA_character_'"
)

expect_identical(paste_quoted(x = NULL, collapse = ", "), "'NULL'")
expect_identical(
  paste_quoted(x = as.factor(NULL), collapse = ", "),
  "'structure(integer(0), levels = character(0), class = \"factor\")'"
)
expect_identical(paste_quoted(logical(0), collapse = ", "), "'logical(0)'")
expect_silent(expect_identical(
  paste_quoted(c("a", "", "c", NA_character_), collapse = ", "),
  "'a', '\"\"', 'c', 'NA_character_'"
))

expect_silent(expect_identical(
  paste_quoted(x = x_fact, collapse = ", "), "'d', 'e', 'f', 'e'"
))
expect_silent(expect_identical(
  paste_quoted(x = x_fact_int, collapse = ", "), "'4', '5', '6', '5'"
))
expect_silent(expect_identical(
  paste_quoted(x = x_fact_num, collapse = ", "),
  "'0.25', '0.3125', '0.375', '0.3125'"
))

for(index_NULL in seq_along(list_input_zerolength)) {
  expect_silent(expect_identical(
    paste_quoted(list_input_zerolength[[index_NULL]], collapse = ", "),
    list_output_zerolength[[index_NULL]]
  ))
}

for(x in list(x_df, as.list(x_df))) {
  expect_silent(expect_identical(paste_quoted(x), x_df_out))
}

expect_silent(expect_identical(paste_quoted(vector(mode = "list")), "'list()'"))

expect_silent(expect_identical(
  paste_quoted(as.matrix(x_df)),
  "'a = c(\"A: 3.14\", \"B: 6.28\")', 'b = c(\"A: 1\", \"B: 2\")'"
))

expect_silent(expect_identical(
  paste_quoted(unname(as.matrix(x_df))),
  "'c(3.14, 6.28)', 'c(1, 2)'"
))

expect_silent(expect_identical(
  paste_quoted(as.matrix(x_df), use_names = FALSE),
  "'c(3.14, 6.28)', 'c(1, 2)'"
))

##### Arguments that should result in an error #####
expect_error(
  paste_quoted(x, sep = c("a", "b")),
  pattern = "is_character(sep) is not TRUE", fixed = TRUE)

expect_error(
  paste_quoted(x, sep = ""),
  pattern = "is_character(sep) is not TRUE", fixed = TRUE)

expect_error(
  paste_quoted(x, sep = character(0)),
  pattern = "is_character(sep) is not TRUE", fixed = TRUE)

expect_error(
  paste_quoted(c(3, 4), sep = 1),
  pattern = "is_character(sep) is not TRUE", fixed = TRUE)

expect_error(
  paste_quoted(c(3, 4), collapse = c("a", "b")),
  pattern = "is_character(collapse) is not TRUE", fixed = TRUE)

expect_error(
  paste_quoted(c(3, 4), collapse = ""),
  pattern = "is_character(collapse) is not TRUE", fixed = TRUE)

expect_error(
  paste_quoted(c(3, 4), collapse = 1),
  pattern = "is_character(collapse) is not TRUE", fixed = TRUE)

expect_error(
  paste_quoted(x, use_names = NA),
  pattern = "is_logical(use_names) is not TRUE", fixed = TRUE)

expect_error(
  paste_quoted(x, use_names = 1),
  pattern = "is_logical(use_names) is not TRUE", fixed = TRUE)


#### Remove objects used in tests ####
rm(collapse, index, index_NULL, list_input, list_input_zerolength, list_output,
   list_output_zerolength, list_unnamed_output, x, x_df, x_df_out, x_fact,
   x_fact_ind, x_fact_int, x_fact_num, x_list)
