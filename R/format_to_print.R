#' Format Values to Print Clearer
#'
#' @param x object to format
#' @param sep non-empty [character string][checkinput::is_character()] used to
#' separate the names and the values if `x` has names and `use_names` is `TRUE`.
#' @param use_names `TRUE` or `FALSE`: should names be included in the returned
#' values? See 'Details'.
#'
#' @details
#' `x` is returned as an object of class [`noquote`] which does **not** show
#' quotes when [printed][print()] but retains the original [type] of `x`.
#'
#' If `use_names` is `TRUE`, [names] of [list]-elements and
#' [column names][colnames] of [data frames][data.frame()] and
#' [matrices][matrix()] are followed by `=`, while other names of `x` and
#' [row names][rownames()] of matrices (but not of data frames, those are
#' dropped) are separated from the values in `x` by the `sep`.
#'
#' Empty quotes (`""`), zero-length objects, and [`NA`]s (but not [`NaN`]s) are
#' modified to show which kind of object is involved when used in
#' [messages][message()], [warnings][warning()], or [error messages][stop()],
#' instead of showing an empty line for empty quotes or zero-length objects, or
#' showing `NA` for any type of `NA`.
#'
#' [Factors][factor()] are coerced to character vectors through [as.character()]
#' before being handled, which might lead to **wrong** type of zero-length
#' objects and `NA`s, see the examples. The handling of factors **might change**
#' in future releases.
#'
#' @returns
#' `x` of class [noquote], possibly coerced to a character vector with modified
#' elements to print them clearer in messages.
#'
#' @seealso
#' [paste_quoted()] to quote the elements produced by `format_to_print()` and
#' concatenate the result to a string;
#' [vect_to_char()] to round values of numeric `x`
#'
#' @examples
#' x <- c(a = 3, b = NA)
#' format_to_print(x)              # c(a: 3, b: NA_real_)
#' format_to_print(x, sep = " = ") # c(a = 3, b = NA_real_)
#' format_to_print(x, use_names = FALSE)   # c(3, NA_real_)
#'
#' # Nicer handling of special values
#' message(format_to_print(NULL))       # NULL
#' message(NULL)                        # <empty>
#' message(format_to_print(logical(0))) # logical(0)
#' message(logical(0))                  # <empty>
#' message(format_to_print(""))         # ""
#' message("")                          # <empty>
#' message(format_to_print(NA))         # NA
#' message(NA)                          # NA
#' message(format_to_print(NA_real_))   # NA_real_
#' message(NA_real_)                    # NA
#'
#' # Handling of lists, data frames and matrices
#' x_list <- list(n = c(a = 3L, y = NA_integer_),
#'                o = c(b = NA_real_, z = 14),
#'                c("c", NA_character_))
#' message(format_to_print(x_list, sep = "~"))
#'
#' # Data frames: column names are followed by ' = ',
#' # columns form separate elements of the character
#' # vector, while rownames are dropped.
#' x_df <- data.frame(n = c(3L, NA_integer_),
#'                    o = c(NA_real_, 14),
#'                    c("c", NA_character_),
#'                    row.names = LETTERS[1:2],
#'                    fix.empty.names = FALSE)
#' message(format_to_print(x_df, sep = "~"))
#'
#' # Matrices: column names are followed by ' = ', columns
#' # form separate elements of the character vector, while
#' # rownames are separated from the values by 'sep'.
#' message(format_to_print(as.matrix(x_df), sep = "~"))
#'
#' x_factor <- factor(c("a", "b", NA_character_, "b"))
#' format_to_print(x_factor) # c(a, b, NA_character_, b)
#' format_to_print(addNA(x_factor)) # same as previous line
#'
#' # Instead of "NA" that is the result of logical NA, the
#' # output of the next example contains 'NA_character_'
#' # because factors are coerced to a vector
#' format_to_print(factor(c(TRUE, FALSE, NA, TRUE)))
#' # c(TRUE, FALSE, NA_character_, TRUE)
#' format_to_print(addNA(factor(c(TRUE, FALSE, NA, TRUE))))
#' # same as the previous line
#'
#' @export
format_to_print <- function(x, sep = ": ", use_names = TRUE) {
  # stop("See updates to checkinput::paste_quoted()")
  stopifnot(checkinput::is_character(sep), checkinput::is_logical(use_names))

  if(!use_names) {
    x <- unname(x)
  }

  if(checkinput::is_zerolength(x)) {
    if(is.null(x)) {
      # To prevent the error: 'attempt to set an attribute on NULL'
      return(noquote("NULL"))
    }
    return(noquote(deparse(x)))
  }

  if(is.matrix(x)) {
    # 'simplify = FALSE' to get a list that is further processed below
    x <- apply(x, MARGIN = 2, FUN = format_to_print,
               sep = sep, use_names = use_names, simplify = FALSE)
  }

  if(is.list(x)) {
    x <- lapply(x, format_to_print, sep = sep, use_names = use_names)
    if(is.null(names(x))) {
      x <- paste(x)
    } else {
      x <- paste(names(x), x, sep = " = ")
    }
    return(noquote(x))
  }

  if(is.factor(x)) {
    # Prevent warning 'In `[<-.factor`(`*tmp*`, bool_NA, value = "NA_integer_"):
    # invalid factor level, NA generated' in the assignment 'x[bool_NA] <- ...'
    # later on for factors with 'NA' in its values but not in its levels, e.g.,
    # when 'x <- addNA(x)' was not called.
    x <- as.character(x)
  }

  if(is.double(x)) {
    bool_NA <- is.na(x) & !is.nan(x)
  } else {
    bool_NA <- is.na(x)
  }

  if(any(bool_NA)) {
    x[bool_NA] <- switch(typeof(x),
                         "logical" = "NA",
                         "double" = "NA_real_",
                         paste0("NA_", typeof(x), "_")
    )
  }

  if(is.character(x)) {
    bool_zchar <- !nzchar(x)
    if(any(bool_zchar)) {
      x[bool_zchar] <- "\"\""
    }
  }

  if(!is.null(names(x))) {
    x <- paste(names(x), x, sep = sep)
  }

  noquote(x)
}
