#' Quote and Concatenate to a String
#'
#' Quote elements of a vector and concatenate the result to a single character
#' string.
#'
#' @param x object to be converted to a single character string.
#' @param collapse non-empty [character string][checkinput::is_character()] used
#' to separate the quoted elements of `x`.
#' @inheritParams format_to_print sep use_names
#'
#' @returns
#' A character string consisting of the elements of `x` surrounded by single
#' quotes, separated by the string given in `collapse`.
#'
#' See 'Details' of [format_to_print()] on the modification of some values in
#' `x` to print them clearer, and on the handling of names and column names.
#'
#' @seealso
#' [format_to_print()] used by `paste_quoted()`;
#' [unpaste_unquote()] for the approximate opposite of `paste_quoted()`
#'
#' [paste0()], [toString()], and [vect_to_char()] for other ways of processing
#' values before printing them
#'
#' [`Quotes`] and [sQuote()] for documentation on quotes
#'
#' @examples
#' x <- c(a = 3, b = NA)
#' paste_quoted(x) # "'a: 3', 'b: NA_real_'"
#' paste_quoted(x, sep = " = ", collapse = "\n")
#' # "'a = 3'\n'b = NA_real_'"
#' paste_quoted(x, use_names = FALSE) # "'3', 'NA_real_'"
#'
#' # Handling of special values
#' paste_quoted(NULL) # "'\"NULL\"'"
#' paste_quoted(logical(0)) # "'logical(0)'"
#' paste_quoted(numeric(0)) # "'numeric(0)'"
#' paste_quoted(character(0)) # "'character(0)'"
#' paste_quoted(NA) # "'NA'"
#' paste_quoted(NA_real_) # "'NA_real_'"
#' paste_quoted(NA_character_) # "'NA_character_'"
#'
#' x_list <- list(a = c(A = 3.14, B = 6.28), b = c(C = 1L, D = 2L))
#' message(paste_quoted(x_list, collapse = ">", sep = "~"))
#'
#' # Data frames: column names are followed by ' = ',
#' # columns are separated by 'collapse',
#' # while rownames of data frames are dropped.
#' x_df <- data.frame(a = c(3.14, 6.28), b = 1:2,
#'                    row.names = LETTERS[1:2])
#' message(paste_quoted(x_df, collapse = ">"))
#'
#' # Matrices: column names are followed by ' = ',
#' # columns are separated by 'collapse', while
#' # rownames are separated from the values by 'sep'.
#' message(paste_quoted(as.matrix(x_df), collapse = ">", sep = "~"))
#'
#' @export
paste_quoted <- function(x, sep = ": ", collapse = ", ", use_names = TRUE) {
  stopifnot(checkinput::is_character(collapse))

  # Same as paste0(sQuote(format_to_print(x), q = FALSE), collapse = collapse)
  # but much faster
  paste0("'",
         paste(format_to_print(x, sep = sep, use_names = use_names),
               collapse = paste0("'", collapse, "'")),
         "'")
}
