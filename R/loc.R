#' Count the code lines in R files
#'
#' `loc_per_file()` counts the code lines in each file. A code line is a
#' physical line that is neither blank nor entirely a comment. The R parser
#' identifies the comments, so a `#` inside a string does not hide a line, and
#' a line inside a multi-line string still counts.
#'
#' @param paths A character vector of paths to R files.
#' @return A named integer vector, one element per path. Each name is the path,
#'   and each value is the number of code lines in that file.
#' @details
#' Three rules decide whether a line counts:
#' - A blank line does not count.
#' - A line holding only a comment does not count. Roxygen lines are comments.
#' - Every other line counts, including a line inside a multi-line string, and
#'   a line of code that ends with a comment.
#'
#' A regular expression alone cannot apply the second rule, because it cannot
#' tell a comment from a `#` inside a string. `loc_per_file()` reads the comment
#' positions from the parser instead, and it errors on a file that R cannot
#' parse.
#' @examples
#' f <- file.path(tempdir(), "checkit_loc_example.R")
#' writeLines(c(
#'   "# a comment, which does not count",
#'   "",
#'   "x <- 1 # a trailing comment, so the line counts",
#'   "y <- 2"
#' ), f)
#'
#' checkit::loc_per_file(f) # 2
#'
#' unlink(f)
#' @family file utilities
#' @seealso [check_package()], which uses this function to find a file above the
#'   limit.
#' @export
loc_per_file <- function(paths) {
  retval <- vapply(paths, loc_one_file, integer(1), USE.NAMES = FALSE)
  names(retval) <- paths
  return(retval)
}

#' Count the code lines in one R file
#'
#' @param path Path to a single R file.
#' @return An integer.
#' @keywords internal
loc_one_file <- function(path) {
  lines <- readLines(path, warn = FALSE)
  if (length(lines) == 0) {
    return(0L)
  }

  # Parse the lines that were read, not the file a second time. Two reads can
  # see two different files, and a file-backed parse reports byte columns while
  # readLines() returns decoded characters.
  parsed <- tryCatch(
    parse(text = lines, keep.source = TRUE),
    error = function(e) {
      stop(
        "Cannot count the code lines in ",
        path,
        ", because R cannot parse it: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  blank <- grepl("^[[:space:]]*$", lines)

  # A comment fills a line only when nothing but whitespace precedes it.
  # `x <- 1 # note` is a code line; `  # note` is not. Locate the comment by
  # its own text rather than by a column index, so the search and the prefix
  # are measured in the same units.
  parse_data <- utils::getParseData(parsed)
  comment_only <- rep(FALSE, length(lines))
  if (!is.null(parse_data) && nrow(parse_data) > 0) {
    comments <- parse_data[parse_data$token == "COMMENT", , drop = FALSE]
    for (i in seq_len(nrow(comments))) {
      line_number <- comments$line1[i]
      if (line_number > length(lines)) {
        next
      }
      line <- lines[line_number]
      position <- regexpr(comments$text[i], line, fixed = TRUE)
      if (position < 1) {
        next
      }
      before <- substr(line, 1, position - 1)
      if (grepl("^[[:space:]]*$", before)) {
        comment_only[line_number] <- TRUE
      }
    }
  }

  return(as.integer(sum(!blank & !comment_only)))
}

#' Is this one whole number that is zero or more, or Inf?
#'
#' @param x The value to test.
#' @return `TRUE` or `FALSE`.
#' @keywords internal
is_loc_limit <- function(x) {
  if (length(x) != 1 || !is.numeric(x) || is.na(x)) {
    return(FALSE)
  }
  return(x >= 0 && (is.infinite(x) || x == round(x)))
}
