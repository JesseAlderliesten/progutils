#### Create objects to use in tests ####
a <- 1:3
names(a) <- letters[a]
b <- a / 7
c <- 1:10
names(c) <- letters[c]
d <- 5:15
names(d) <- letters[d]

x_in <- c(am = -1, bm = -2, i = 9, j = 10, z = 26, a = 1, b = 2, c = 3)
x_in_InfNa <- c(x_in[1:3], l = NA, m = NaN, n = Inf, o = -Inf, x_in[4:8])
x_in_char <- c(a = "abc", b = "def", c = "this is text")
x_out_named <- paste(names(x_in), x_in, sep = ": ", collapse = ", ")
x_out_nonint <- toString(signif(x = x_in / 8, digits = 2))
x_out_char <- "a: abc, b: def, c: this is text"
x_fact_ind <- c(4:6, 5L)
x_fact <- as.factor(letters[x_fact_ind])
x_fact_int <- as.factor(x_fact_ind)
x_fact_num <- as.factor(x_fact_ind / 16)

x_list <- list(n = c(a = 3L, y = NA_integer_),
               o = c(b = NA_real_, z = 14),
               c("c", NA_character_))
x_df <- data.frame(n = c(3L, NA_integer_),
                   o = c(NA_real_, 14),
                   c("c", NA_character_),
                   row.names = LETTERS[1:2], fix.empty.names = FALSE)
x_matrix <- matrix(data = c(1:12), nrow = 3,
                   dimnames = list(letters[1:3], LETTERS[1:4]))


#### Test the examples ####
expect_identical(vect_to_char(x = a), "a: 1, b: 2, c: 3")
expect_identical(vect_to_char(x = a, collapse = NULL), c("a: 1", "b: 2", "c: 3"))
expect_identical(vect_to_char(x = unname(a)), "1, 2, 3")

expect_identical(
  vect_to_char(x = b, signif = 7), "a: 0.1428571, b: 0.2857143, c: 0.4285714")
expect_identical(
  vect_to_char(x = b, signif = 2, sep = " = ", collapse = " and ", width = 15),
  "a = 0.14 and b\n= 0.29 and c =\n0.43")
expect_identical(vect_to_char(x = 1e3 / 7, signif = 2), "143")

expect_identical(vect_to_char(x = x_in_char), x_out_char)
expect_identical(vect_to_char(x = unname(x_in_char)), "abc, def, this is text")

expect_identical(vect_to_char(logical(0)), "logical(0)")
expect_message(message(logical(0)), pattern = "")
expect_message(message(vect_to_char(logical(0))),
               pattern = "logical(0)", strict = TRUE, fixed = TRUE)

expect_silent(
  expect_identical(
    vect_to_char(x = list(p1 = c(a = - 1/3, x = NA_real_),
                          p2 = b, p3 = unname(b)), signif = 2),
    paste0("p1 = a: -0.33, x: NA_real_; p2 = a: 0.14, b: 0.29, c:",
           " 0.43; p3 = 0.14, 0.29, 0.43"))
)

expect_identical(
  paste0(vect_to_char(c(table(c(c, d))), sep = " (", collapse =  "), "), ")"),
  paste0("1 (1), 2 (1), 3 (1), 4 (1), 5 (2), 6 (2), 7 (2), 8 (2), 9 (2),",
         " 10 (2), 11 (1), 12 (1), 13 (1), 14 (1), 15 (1)"))


#### Tests ####
expect_identical(vect_to_char(x = NULL), "NULL")
expect_identical(vect_to_char(x = character(0L)), "character(0)")
expect_identical(vect_to_char(x = logical(0L)), "logical(0)")
expect_identical(vect_to_char(x = numeric(0)), "numeric(0)")
expect_identical(vect_to_char(x = double(0L)), "numeric(0)")
expect_identical(vect_to_char(x = integer(0L)), "integer(0)")
expect_identical(vect_to_char(x = c("a", "", "c", NA_character_)),
                 "a, \"\", c, NA_character_")

expect_identical(vect_to_char(x = NA), "NA")
expect_identical(vect_to_char(x = NA_character_), "NA_character_")
expect_identical(vect_to_char(x = NA_real_), "NA_real_")
expect_identical(vect_to_char(x = NA_integer_), "NA_integer_")

expect_silent(expect_identical(
  vect_to_char(as.factor(NULL)),
  "structure(integer(0), levels = character(0), class = \"factor\")"
))
expect_silent(expect_identical(
  vect_to_char(as.factor(numeric(0))),
  "structure(integer(0), levels = character(0), class = \"factor\")"
))
expect_silent(expect_identical(
  vect_to_char(as.factor(c("a", "", "c", NA_character_))),
  "a, \"\", c, NA_character_"))

expect_silent(expect_identical(vect_to_char(x = x_in), x_out_named))
expect_silent(expect_identical(vect_to_char(x = unname(x_in)),
                               toString(x_in)))

expect_silent(expect_identical(vect_to_char(x = x_in_char), x_out_char))
expect_silent(expect_identical(vect_to_char(x = unname(x_in_char)),
                               "abc, def, this is text"))
x_char_newlines <- paste0(x_in_char[1], ", ", x_in_char[2], "\n", x_in_char[3])
expect_silent(
  expect_identical(
    vect_to_char(x = x_char_newlines, ignore_newlines = FALSE),
    x_char_newlines)
)
expect_silent(
  expect_identical(
    vect_to_char(x = x_char_newlines, ignore_newlines = TRUE),
    "abc, def this is text")
)
expect_silent(expect_identical(
  vect_to_char(x = x_in / 8, signif = 2L),
  paste(names(x_in), signif(x = x_in / 8, digits = 2L), sep = ": ",
        collapse = ", ")))
expect_silent(expect_identical(vect_to_char(x = unname(x_in) / 8, signif = 2L),
                               x_out_nonint))

expect_silent(expect_identical(
  vect_to_char(x = x_in / 8, signif = 2L),
  paste(names(x_in), signif(x = x_in / 8, digits = 2), sep = ": ",
        collapse = ", ")))
expect_silent(expect_identical(vect_to_char(x = unname(x_in) / 8, signif = 2L),
                               x_out_nonint))

expect_silent(expect_identical(
  vect_to_char(x = x_in, sep = "=", collapse = " & "),
  gsub(pattern = ", ", replacement = " & ",
       x = gsub(pattern = ": ", replacement = "=", x = x_out_named, fixed = TRUE),
       fixed = TRUE)))

expect_silent(expect_identical(
  vect_to_char(x = x_in_char, sep = "=", collapse = " & "),
  gsub(pattern = ", ", replacement = " & ",
       x = gsub(pattern = ": ", replacement = "=", x = x_out_char, fixed = TRUE),
       fixed = TRUE)))

expect_silent(
  expect_identical(
    vect_to_char(x = x_in_InfNa),
    paste0("am: -1, bm: -2, i: 9, l: NA_real_, m: NaN,",
           " n: Inf, o: -Inf, j: 10, z: 26, a: 1, b: 2, c: 3")
  )
)

expect_silent(
  expect_identical(
    vect_to_char(x = c(m = 100 / 7), signif = Inf),
    "m: 14.2857142857143"
  )
)

expect_silent(
  expect_identical(vect_to_char(x = c(10^c(-1, 5) / 7)), "0.0143, 14286"))

expect_silent(expect_identical(vect_to_char(x = x_fact), "d, e, f, e"))
expect_silent(expect_identical(vect_to_char(x = x_fact_int), "4, 5, 6, 5"))
expect_silent(expect_identical(vect_to_char(x = x_fact_num),
                               "0.25, 0.3125, 0.375, 0.3125"))

out_p1 <- paste0("am: -1, bm: -2, i: 9, l: NA_real_, m:\nNaN, n: Inf, o: -Inf, j: 10,",
                 " z: 26, a:\n1, b: 2, c: 3; a: 0.14, b: 0.29, c:\n0.43; 0.14, 0.29, 0.43")

expect_silent(expect_identical(
  vect_to_char(x = list(x_in_InfNa, b, unname(b), "ab\ncd"),
               signif = 2, width = 40, ignore_newlines = TRUE),
  paste0(out_p1, "; ab cd")))

expect_silent(expect_identical(
  vect_to_char(x = list(x_in_InfNa, b, unname(b), "ab\ncd"),
               signif = 2, width = 40, ignore_newlines = FALSE),
  paste0(out_p1, "; ab\ncd")))

out_p2 <- paste0("p1 = am: -1, bm: -2, i: 9, l: NA_real_,\nm: NaN, n: Inf,",
                 " o: -Inf, j: 10, z: 26,\na: 1, b: 2, c: 3;",
                 " p2 = a: 0.14, b: 0.29,\nc: 0.43;",
                 " p3 = 0.14, 0.29, 0.43")

expect_silent(expect_identical(
  vect_to_char(x = list(p1 = x_in_InfNa, p2 = b, p3 = unname(b), p4 = "a\nb\nc\nd"),
               signif = 2, width = 40, ignore_newlines = TRUE),
  paste0(out_p2, "; p4 = a b\nc d")))

expect_silent(expect_identical(
  vect_to_char(x = list(p1 = x_in_InfNa, p2 = b, p3 = unname(b), p4 = "ab\ncd"),
               signif = 2, width = 40, ignore_newlines = FALSE),
  paste0(out_p2, "; p4 = ab\ncd")))

out_p3 <- paste0("p1 = am | -1 & bm | -2 & i | 9 & l |\nNA_real_ & m | NaN &",
                 " n | Inf & o | -Inf\n& j | 10 & z | 26 & a | 1 & b | 2 &",
                 " c |\n3; p2 = a | 0.14 & b | 0.29 & c | 0.43;\np3 = 0.14 &",
                 " 0.29 & 0.43")
expect_silent(expect_identical(
  vect_to_char(x = list(p1 = x_in_InfNa, p2 = b, p3 = unname(b), p4 = "\nabc"),
               signif = 2, width = 40, sep = " | ", collapse = " & ",
               ignore_newlines = TRUE),
  paste0(out_p3, "; p4 = abc")))

expect_silent(expect_identical(
  vect_to_char(x = list(p1 = x_in_InfNa, p2 = b, p3 = unname(b), p4 = "\nabc"),
               signif = 2, width = 40, sep = " | ", collapse = " & ",
               ignore_newlines = FALSE),
  paste0(out_p3, "; p4 =\nabc")))

expect_identical(
  vect_to_char(x = x_list, sep = ": ", collapse = ", "),
  "n = a: 3, y: NA_integer_; o = b: NA_real_, z: 14; = c, NA_character_"
)
expect_identical(
  vect_to_char(x = x_list, sep = ", ", collapse = ": "),
  "n = a, 3: y, NA_integer_; o = b, NA_real_: z, 14; = c: NA_character_"
)

expect_identical(
  vect_to_char(x = x_df, sep = ": ", collapse = ", "),
  paste0("n = c(\"3\", \"NA_integer_\"), o = c(\"NA_real_\", \"14\"),",
         " = c(\"c\", \"NA_character_\")")
)
expect_identical(
  vect_to_char(x = x_df, sep = ", ", collapse = ": "),
  paste0("n = c(\"3\", \"NA_integer_\"): o = c(\"NA_real_\", \"14\"):",
         " = c(\"c\", \"NA_character_\")")
)

expect_identical(
  vect_to_char(x = x_matrix, sep = ": ", collapse = ", "),
  paste0("A = c(\"a: 1\", \"b: 2\", \"c: 3\"), B = c(\"a: 4\", \"b: 5\", \"c: 6\"),",
         " C = c(\"a: 7\", \"b: 8\", \"c: 9\"), D = c(\"a: 10\", \"b: 11\", \"c: 12\")")
)
expect_identical(
  vect_to_char(x = x_matrix, sep = ", ", collapse = ": "),
  paste0("A = c(\"a, 1\", \"b, 2\", \"c, 3\"): B = c(\"a, 4\", \"b, 5\", \"c, 6\"):",
         " C = c(\"a, 7\", \"b, 8\", \"c, 9\"): D = c(\"a, 10\", \"b, 11\", \"c, 12\")")
)

# 'signif' is rounded to nearest positive integer if it is not 'Inf'
expect_silent(
  expect_identical(
    vect_to_char(x = x_in, signif = 0L),
    vect_to_char(x = x_in, signif = 1L)
  )
)

expect_error(vect_to_char(x = x_in, signif = c(3L, 4L)),
             pattern = "checkinput::is_number(signif) is not TRUE",
             fixed = TRUE)

expect_error(vect_to_char(x = x_in, sep = c(":", "=")),
             pattern = "checkinput::is_character(sep) is not TRUE",
             fixed = TRUE)

expect_error(vect_to_char(x = x_in, sep = NULL),
             pattern = "checkinput::is_character(sep) is not TRUE",
             fixed = TRUE)

expect_error(vect_to_char(x = x_in, sep = 3),
             pattern = "checkinput::is_character(sep) is not TRUE",
             fixed = TRUE)

expect_error(vect_to_char(x = x_in, collapse = c(":", "=")),
             pattern = "checkinput::is_character(collapse) is not TRUE",
             fixed = TRUE)

expect_error(vect_to_char(x = x_in, collapse = 3),
             pattern = "checkinput::is_character(collapse) is not TRUE",
             fixed = TRUE)

expect_silent(expect_identical(
  vect_to_char(x = x_in / 8, signif = 2, collapse = NULL),
  paste(names(x_in), signif(x = x_in / 8, digits = 2), sep = ": ")))

expect_silent(expect_identical(
  vect_to_char(x = unname(x_in / 8), signif = 2L, collapse = NULL),
  paste(signif(x = x_in / 8, digits = 2))))

expect_identical(
  vect_to_char(x = x_list, sep = ": ", collapse = ", "),
  "n = a: 3, y: NA_integer_; o = b: NA_real_, z: 14; = c, NA_character_"
)
expect_identical(
  vect_to_char(x = x_list, sep = ", ", collapse = ": "),
  "n = a, 3: y, NA_integer_; o = b, NA_real_: z, 14; = c: NA_character_"
)

#### Remove objects used in tests ####
rm(a, b, c, d, out_p1, out_p2, out_p3, x_char_newlines, x_df, x_fact,
   x_fact_ind, x_fact_int, x_fact_num, x_in, x_in_char, x_in_InfNa, x_list,
   x_matrix, x_out_char, x_out_named, x_out_nonint)
