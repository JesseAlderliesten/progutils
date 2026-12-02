#### Create objects to use in tests ####
x <- "123 567 911 141 719 123 262 931"
nchar_x <- nchar(x)
x_text <- "A piece\nof text that you want to wrap over multiple lines"
x_text_nospace <- gsub(pattern = " ", replacement = "", x = x_text, fixed = TRUE)
x_last <- "123 567 911 141 719 123 262\n931"
x_multiple <- "123 567 911\n141 719 123\n262 931"
x_multiple_early <- "123\n567\n911 141 719 123 262 931"
x_nonspace_blanks <- "123\f567\n911 141\f719\t123\t262\t931"
x_single <- "123 567\n911 141 719 123 262 931"
expect_x_early <- "123\n567\n911 141 719\n123 262 931"
x_single_blank <- paste0(" \t ", x_single)

warn_too_long <- paste0("Width of 1 text fragments (11 characters) exceeds",
                        " 'width' (10 characters)")


#### Test the examples ####
expect_identical(wrap_text(x_text, width = 20, ignore_newlines = TRUE),
                 "A piece of text that\nyou want to wrap\nover multiple lines")
expect_identical(wrap_text(x_text, width = 20, ignore_newlines = FALSE),
                 "A piece\nof text that you\nwant to wrap over\nmultiple lines")

expect_identical(wrap_text(NULL), "NULL")
expect_identical(wrap_text(NA_character_), "NA_character_")
expect_identical(wrap_text(NA_real_), "NA_double_")
expect_identical(wrap_text(numeric(0)), "double(0)")
expect_identical(wrap_text(""), "\"\"")


#### Test other sections ####
##### Value #####
expect_identical(
  wrap_text(x = "a  b \tc\t d\t\te  f   g  h.  i?  j!  k'  l\"  m"),
  "a b c d e f g h.  i?  j!  k' l\" m")


##### Programming note #####
expect_identical(
  wrap_text(x_text, width = 15),
  paste0(strwrap(x_text, width = 15 + 1), collapse = "\n"))

##### Note #####
expect_warning(
  expect_identical(
    wrap_text(x = paste0(x_text, x_text_nospace), width = 15, warn_length = TRUE),
    paste0("A piece of text\nthat you want\nto wrap over\nmultiple\nlines",
           x_text_nospace)),
  pattern = paste0("Width of 1 text fragments (40 characters) exceeds 'width'",
                   " (15 characters)"),
  strict = TRUE, fixed = TRUE)

expect_silent(
  expect_identical(
    wrap_text(x = paste0(x_text, x_text_nospace), width = 15, warn_length = FALSE),
    paste0("A piece of text\nthat you want\nto wrap over\nmultiple\nlines",
           x_text_nospace))
)

#### Tests ####
expect_silent(expect_identical(wrap_text(x = "", width = 1L), "\"\""))

for(width in (nchar_x - 10L):(nchar_x + 3L)) {
  expect_silent(expect_true(max(lapply(
    X = strsplit(x = wrap_text(x, width = width),
                 split = "\\n", fixed = FALSE),
    FUN = nchar)[[1]]) <= width))
}

# newline ignored, width => nchar_x: x not wrapped, existing newline removed
expect_identical(wrap_text(x = x, width = nchar_x), x)
expect_identical(wrap_text(x = x, width = nchar_x + 1L), x)
expect_identical(wrap_text(x = x_single, width = nchar_x), x)
expect_identical(wrap_text(x = x_single, width = nchar_x + 1L), x)


# newline kept: x wrapped at existing newline
expect_identical(
  wrap_text(x = x_single, width = nchar_x - 8L, ignore_newlines = FALSE),
  x_single)
expect_identical(
  wrap_text(x = x_single, width = nchar_x, ignore_newlines = FALSE),
  x_single)
expect_identical(
  wrap_text(x = x_single, width = nchar_x + 1L, ignore_newlines = FALSE),
  x_single)
expect_identical(
  wrap_text(x = x_single,
            width = nchar_x - regexpr(pattern = "\n", text = x_single,
                                      fixed = TRUE)[[1]],
            ignore_newlines = FALSE),
  x_single)

# width < nchar_x: x wrapped at the last space
expect_identical(wrap_text(x = x, width = nchar_x - 1L), x_last)
expect_identical(wrap_text(x = x_single, width = nchar_x - 1L), x_last)

# width < nchar_x but x wrapped at newline that is kept
expect_identical(
  wrap_text(x = x_single, width = nchar_x - 8L, ignore_newlines = FALSE),
  x_single)

##### 'x' ends with newline or blank #####
expect_identical(
  wrap_text(x = paste0(x, "\n"), width = 12L, ignore_newlines = FALSE),
  paste0(x_multiple, "\n"))
expect_identical(
  wrap_text(x = paste0(x, "\n"), width = 12L, ignore_newlines = TRUE),
  paste0(x_multiple, " "))
expect_identical(
  wrap_text(x = paste0(x, "\n"), width = 99L, ignore_newlines = FALSE),
  paste0(x, "\n"))
expect_identical(
  wrap_text(x = paste0(x, "\n"), width = 99L, ignore_newlines = TRUE),
  paste0(x, " "))

expect_identical(
  wrap_text(x = paste0(x, " "), width = 12L, ignore_newlines = FALSE),
  paste0(x_multiple, " "))
expect_identical(
  wrap_text(x = paste0(x, " "), width = 12L, ignore_newlines = TRUE),
  paste0(x_multiple, " "))
expect_identical(
  wrap_text(x = paste0(x, " "), width = 99L, ignore_newlines = FALSE),
  paste0(x, " "))
expect_identical(
  wrap_text(x = paste0(x, " "), width = 99L, ignore_newlines = TRUE),
  paste0(x, " "))

expect_identical(
  wrap_text(x = paste0(x, "\n\n\n"), width = 12L, ignore_newlines = FALSE),
  paste0(x_multiple, "\n\n\n"))
expect_identical(
  wrap_text(x = paste0(x, "\n\n\n"), width = 12L, ignore_newlines = TRUE),
  paste0(x_multiple, " "))
expect_identical(
  wrap_text(x = paste0(x, "\n\n\n"), width = 99L, ignore_newlines = FALSE),
  paste0(x, "\n\n\n"))
expect_identical(
  wrap_text(x = paste0(x, "\n\n\n"), width = 99L, ignore_newlines = TRUE),
  paste0(x, " "))

expect_identical(
  wrap_text(x = paste0(x, "   "), width = 12L, ignore_newlines = FALSE),
  paste0(x_multiple, " "))
expect_identical(
  wrap_text(x = paste0(x, "   "), width = 12L, ignore_newlines = TRUE),
  paste0(x_multiple, " "))
expect_identical(
  wrap_text(x = paste0(x, "   "), width = 99L, ignore_newlines = FALSE),
  paste0(x, " "))
expect_identical(
  wrap_text(x = paste0(x, "   "), width = 99L, ignore_newlines = TRUE),
  paste0(x, " "))

##### x wrapped multiple times #####
expect_identical(wrap_text(x = x, width = 12L), x_multiple)
expect_identical(wrap_text(x = x_multiple_early, width = 12L), x_multiple)
expect_identical(wrap_text(x = x_multiple_early, width = 12L,
                           ignore_newlines = FALSE),
                 expect_x_early)

##### Start with blank characters #####
expect_identical(
  wrap_text(x = paste0(" \t ", x), width = 80L, ignore_newlines = TRUE),
  paste0(" ", x))
expect_identical(
  wrap_text(x = x_single_blank, width = 80L, ignore_newlines = TRUE),
  paste0(" ", x))
expect_identical(
  wrap_text(x = paste0(" \t ", x), width = 80L, ignore_newlines = FALSE),
  paste0(" ", x))
expect_identical(
  wrap_text(x = x_single_blank, width = 80L, ignore_newlines = FALSE),
  paste0(" ", x_single))

expect_identical(
  wrap_text(x = paste0(" \t ", x), width = 12L, ignore_newlines = TRUE),
  paste0(" ", x_multiple))
expect_identical(
  wrap_text(x = x_single_blank, width = 12L, ignore_newlines = TRUE),
  paste0(" ", x_multiple))
expect_identical(
  wrap_text(x = paste0(" \t ", x), width = 12L, ignore_newlines = FALSE),
  paste0(" ", x_multiple))
expect_identical(
  wrap_text(x = x_single_blank, width = 12L, ignore_newlines = FALSE),
  " 123 567\n911 141 719\n123 262 931")

##### Start with newlines #####
expect_identical(
  wrap_text(x = paste0("\n", x), width = nchar_x + 1L, ignore_newlines = TRUE),
  paste0(" ", x))
expect_identical(
  wrap_text(x = paste0("\n\n\n", x), width = nchar_x + 1L, ignore_newlines = TRUE),
  paste0(" ", x))

expect_identical(
  wrap_text(x = paste0("\n", x), width = nchar_x + 1L, ignore_newlines = FALSE),
  paste0("\n", x))
expect_identical(
  wrap_text(x = paste0("\n\n\n", x), width = nchar_x + 1L, ignore_newlines = FALSE),
  paste0("\n\n\n", x))

##### Fragments longer than width #####
expect_warning(expect_identical(
  wrap_text(x = "12345678911", width = 10L, warn_length = TRUE),
  "12345678911"),
  pattern = warn_too_long, strict = TRUE, fixed = TRUE)

expect_silent(expect_identical(
  wrap_text(x = "12345678911", width = 10L, warn_length = FALSE),
  "12345678911"))

expect_warning(expect_identical(
  wrap_text(x = "12345678911 XXX YYY ZZZZZZ", width = 10L, warn_length = TRUE),
  "12345678911\nXXX YYY\nZZZZZZ"),
  pattern = warn_too_long, strict = TRUE, fixed = TRUE)

expect_silent(expect_identical(
  wrap_text(x = "12345678911 XXX YYY ZZZZZZ", width = 10L, warn_length = FALSE),
  "12345678911\nXXX YYY\nZZZZZZ"))

expect_warning(expect_identical(
  wrap_text(x = "XXX YYY 12345678911 ZZZZZZ", width = 10L, warn_length = TRUE),
  "XXX YYY\n12345678911\nZZZZZZ"),
  pattern = warn_too_long, strict = TRUE, fixed = TRUE)

expect_warning(expect_identical(
  wrap_text(x = "XXX YYY ZZZZZZ 12345678911", width = 10L, warn_length = TRUE),
  "XXX YYY\nZZZZZZ\n12345678911"),
  pattern = warn_too_long, strict = TRUE, fixed = TRUE)

expect_warning(expect_identical(
  wrap_text(x = "123456789111315 XXX YYY 1234567891113 ZZZZZZ 12345678911",
            width = 10L, warn_length = TRUE),
  "123456789111315\nXXX YYY\n1234567891113\nZZZZZZ\n12345678911"),
  pattern = paste0("Width of 3 text fragments (15, 13, 11 characters) exceeds",
                   " 'width' (10 characters)"), strict = TRUE, fixed = TRUE)

##### NAs #####
expect_identical(
  wrap_text(list(NA_character_, NA, NA_integer_, NA_real_, NA_complex_), width = 25),
  "NA_character_; NA;\nNA_integer_; NA_double_;\nNA_complex_"
)

##### zero-length x #####
expect_identical(wrap_text(NULL), "NULL")
expect_identical(wrap_text(character(0)), "character(0)")
expect_identical(wrap_text(integer(0)), "integer(0)")
expect_identical(wrap_text(numeric(0)), "double(0)")

##### x of length > 1 #####
expect_identical(
  wrap_text(x = letters[1:3], width = Inf), "a b c")

expect_identical(
  wrap_text(x = 1:3, width = Inf), "1 2 3")
expect_identical(
  wrap_text(x = 1:3, width = 3L), "1 2\n3")

expect_identical(
  wrap_text(x = c(x, x_single), width = 11L, ignore_newlines = TRUE),
  paste0(x_multiple, " 123\n567 911 141\n719 123 262\n931"))

expect_identical(
  wrap_text(x = c(x, x_single), width = 11L, ignore_newlines = FALSE),
  paste0(c(x_multiple, expect_x_early), collapse = " "))

expect_identical(
  wrap_text(x = c(x, x_single), width = 100L),
  paste0(c(x, x), collapse = " "))

##### x with non-space blanks #####
expect_identical(
  wrap_text(x = x_nonspace_blanks, width = 11L, ignore_newlines = FALSE),
  "123\f567\n911 141\f719\n123 262 931")

##### width #####
expect_error(
  wrap_text(x = x, width = 0L),
  pattern = "is_natural(width) is not TRUE", fixed = TRUE)

expect_error(
  wrap_text(x = x, width = 10.1),
  pattern = "is_natural(width) is not TRUE", fixed = TRUE)

expect_warning(
  expect_identical(
    wrap_text(x = x, width = 1L, warn_length = TRUE),
    "123\n567\n911\n141\n719\n123\n262\n931"),
  pattern = paste0("Width of 8 text fragments (3, 3, 3, 3, 3, 3, 3, 3 characters)",
                   " exceeds 'width' (1 characters)"), strict = TRUE, fixed = TRUE)


#### Remove objects used in tests ####
rm(expect_x_early, width, nchar_x, warn_too_long, x, x_last, x_multiple,
   x_multiple_early, x_nonspace_blanks, x_single, x_single_blank, x_text,
   x_text_nospace)
