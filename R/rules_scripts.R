# The rules comment_share, no_environment_variables and no_escape_hatches.
# They read the files of files$scripts or files$scripts_sorted. Each rule
# parses each file and runs no code of it.

# The rule comment_share: in each file of files$scripts_sorted, the comment
# lines are at most the share `limit` of the lines that are not blank. A file
# that R cannot parse fails loc_per_file, so this rule skips it.
rule_comment_share <- function(path, files, limit) {
  rule <- "comment_share"
  out <- list()
  for (f in files$scripts_sorted) {
    n <- comment_counts(file.path(path, f))
    if (is.null(n) || n[["lines"]] == 0) {
      next
    }
    share <- n[["comments"]] / n[["lines"]]
    if (share > limit) {
      out[[f]] <- finding_rows(
        rule,
        "WARN",
        f,
        paste0(
          f,
          ": ",
          n[["comments"]],
          " of ",
          n[["lines"]],
          " lines that are not blank are comments, ",
          percent_text(share),
          ", above the limit of ",
          percent_text(limit)
        )
      )
    }
  }
  return(bind_findings(out))
}

# TRUE for each comment of `text` that is a section marker: text, and then
# four or more of = or - at the end, as in "# PART 1 ====".
is_section_marker <- function(text) {
  marker <- "[=-]{4,}[[:space:]]*$"
  before <- sub(marker, "", sub("^#+", "", text))
  return(grepl(marker, text) & grepl("[[:alnum:]]", before))
}

# The comment lines and the lines that are not blank of the file `file`, or
# NULL when R cannot parse it. The parse data decides what is a comment, so
# a "#" in a string does not count. A line with code and a comment counts as
# a comment line. A section marker does not.
comment_counts <- function(file) {
  exprs <- parse_or_null(file, keep_source = TRUE)
  if (is.null(exprs)) {
    return(NULL)
  }
  tokens <- utils::getParseData(exprs)
  comments <- tokens[tokens$token == "COMMENT", , drop = FALSE]
  comments <- comments[!is_section_marker(comments$text), , drop = FALSE]
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  return(c(
    comments = length(unique(comments$line1)),
    lines = sum(nzchar(trimws(lines)))
  ))
}

# A share as a percent for a detail, for example 25 or 26.7.
percent_text <- function(x) {
  return(paste0(format(round(100 * x, 1)), "%"))
}

# The rule no_environment_variables: no file of files$scripts, in the order
# of files$scripts, calls or names Sys.getenv or Sys.setenv. A file that R
# cannot parse is a FAIL.
rule_no_environment_variables <- function(path, files) {
  rule <- "no_environment_variables"
  out <- list()
  for (f in files$scripts) {
    exprs <- parse_or_null(file.path(path, f), keep_source = TRUE)
    if (is.null(exprs)) {
      out[[f]] <- finding_rows(
        rule,
        "FAIL",
        f,
        paste0(f, ": R cannot parse it")
      )
      next
    }
    tokens <- utils::getParseData(exprs)
    hits <- tokens[
      tokens$token %in%
        c("SYMBOL_FUNCTION_CALL", "SYMBOL") &
        tokens$text %in% c("Sys.getenv", "Sys.setenv"),
      ,
      drop = FALSE
    ]
    if (nrow(hits) > 0) {
      out[[f]] <- finding_rows(
        rule,
        "FAIL",
        f,
        paste0(
          f,
          ": ",
          paste0(hits$text, " on line ", hits$line1, collapse = ", ")
        )
      )
    }
  }
  return(bind_findings(out))
}

# The functions that the rule no_escape_hatches warns on a call of, each
# with the package that a call MAY name with `::` or `:::`. A call of the
# same name from another package passes.
escape_hatch_calls <- c(
  suppressWarnings = "base",
  suppressMessages = "base",
  try = "base",
  tryCatch = "base",
  withCallingHandlers = "base"
)

# The rule no_escape_hatches: no file of files$scripts_sorted calls a
# function of escape_hatch_calls, at any depth. A file that R cannot parse
# fails loc_per_file, so this rule skips it.
rule_no_escape_hatches <- function(path, files) {
  rule <- "no_escape_hatches"
  out <- list()
  for (f in files$scripts_sorted) {
    tokens <- file_tokens(file.path(path, f))
    is_call <- tokens$token == "SYMBOL_FUNCTION_CALL" &
      tokens$text %in% names(escape_hatch_calls)
    package <- vapply(
      which(is_call),
      function(i) return(call_package(tokens, i)),
      character(1)
    )
    own <- is.na(package) | package == escape_hatch_calls[tokens$text[is_call]]
    hit <- which(is_call)[own]
    out[[f]] <- finding_rows(
      rule,
      "WARN",
      rep(f, length(hit)),
      paste0(
        f,
        ":",
        tokens$line1[hit],
        ": ",
        tokens$text[hit],
        "()",
        recycle0 = TRUE
      )
    )
  }
  return(bind_findings(out))
}

# The parse data of the file `file` in the order of the file, with the
# backticks of a quoted call name removed. No row for a file that R cannot
# parse.
file_tokens <- function(file) {
  tokens <- utils::getParseData(parse_or_null(file, keep_source = TRUE))
  if (is.null(tokens)) {
    return(data.frame(
      token = character(0),
      text = character(0),
      line1 = integer(0),
      col1 = integer(0),
      id = integer(0),
      parent = integer(0)
    ))
  }
  tokens <- tokens[order(tokens$line1, tokens$col1), , drop = FALSE]
  quoted <- tokens$token == "SYMBOL_FUNCTION_CALL"
  tokens$text[quoted] <- gsub("`", "", tokens$text[quoted], fixed = TRUE)
  return(tokens)
}

# The package that the call at row `i` of the parse data `tokens` names with
# `::` or `:::`, or NA when it names none.
call_package <- function(tokens, i) {
  package <- tokens$text[
    tokens$parent == tokens$parent[i] & tokens$token == "SYMBOL_PACKAGE"
  ]
  if (length(package) == 0) {
    return(NA_character_)
  }
  return(package[[1]])
}

# The strings `x` as one list in prose: "a", "a or b", "a, b or c".
or_list <- function(x) {
  n <- length(x)
  if (n == 1) {
    return(x)
  }
  return(paste(paste(x[-n], collapse = ", "), "or", x[n]))
}
