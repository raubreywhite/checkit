# The rule no_local_assign and its constructs.

# The functions that the rule no_local_assign fails on a call of, each with
# the package that a call MAY name with `::` or `:::`. A call of the same
# name from another package passes.
local_assign_calls <- c(
  local = "base",
  assign = "base",
  delayedAssign = "base",
  assignInNamespace = "utils",
  assignInMyNamespace = "utils"
)

# The operators that the rule no_local_assign fails on. `<-`, `->`, `=` and
# the `:=` of data.table pass.
local_assign_operators <- c("<<-", "->>")

# The constructs of the rule no_local_assign, as its parameter forbid and its
# findings write them: each call with (), and each operator.
local_assign_constructs <- function() {
  return(c(paste0(names(local_assign_calls), "()"), local_assign_operators))
}

# The detail of the PASS line of no_local_assign for the constructs
# `forbid`, in the order of local_assign_constructs(), with the subject
# `subject` at the start.
local_assign_pass_detail <- function(forbid, subject = "no .R file") {
  forbid <- intersect(local_assign_constructs(), forbid)
  calls <- sub("\\(\\)$", "", forbid[endsWith(forbid, "()")])
  ops <- forbid[!endsWith(forbid, "()")]
  parts <- c(
    if (length(calls) > 0) paste("calls", or_list(calls)),
    if (length(ops) > 0) paste("uses", or_list(ops))
  )
  return(paste(subject, paste(parts, collapse = ", or ")))
}

# The rule no_local_assign: no file of files$code, in radix order, calls a
# function of local_assign_calls or uses an operator of
# local_assign_operators, at any depth, when `forbid` names it. It parses
# each file and runs no code of it. A file that R cannot parse fails
# loc_per_file, so this rule skips it.
rule_no_local_assign <- function(path, files, forbid) {
  rule <- "no_local_assign"
  out <- list()
  for (f in sort(files$code, method = "radix")) {
    hits <- local_assign_hits(file.path(path, f))
    hits <- hits[hits$construct %in% forbid, , drop = FALSE]
    if (nrow(hits) > 0) {
      out[[f]] <- finding_rows(
        rule,
        "FAIL",
        rep(f, nrow(hits)),
        paste0(f, ":", hits$line, ": ", hits$construct)
      )
    }
  }
  return(bind_findings(out))
}

# The uses of local_assign_calls and local_assign_operators in the file
# `file`, as a data.frame with the columns `line` and `construct`, in the
# order of the file. The parse data finds them, so a word in a comment or a
# string, a variable and an argument name do not count. Empty for a file
# that R cannot parse.
local_assign_hits <- function(file) {
  tokens <- file_tokens(file)
  if (nrow(tokens) == 0) {
    return(data.frame(line = integer(0), construct = character(0)))
  }
  is_call <- tokens$token == "SYMBOL_FUNCTION_CALL" &
    tokens$text %in% names(local_assign_calls)
  package <- vapply(
    which(is_call),
    function(i) return(call_package(tokens, i)),
    character(1)
  )
  own <- is.na(package) |
    package == local_assign_calls[tokens$text[is_call]]
  is_call[which(is_call)[!own]] <- FALSE
  is_operator <- tokens$token %in%
    c("LEFT_ASSIGN", "RIGHT_ASSIGN") &
    tokens$text %in% local_assign_operators
  hit <- is_call | is_operator
  return(data.frame(
    line = tokens$line1[hit],
    construct = ifelse(
      is_call[hit],
      paste0(tokens$text[hit], "()"),
      tokens$text[hit]
    )
  ))
}

# The check of the parameter forbid of no_local_assign: a list of the
# constructs of local_assign_constructs().
check_forbid_constructs <- function(entry, name, config) {
  if ("forbid" %in% names(entry)) {
    entry$forbid <- check_forbid_param(
      entry$forbid,
      paste0(config, ": rules: ", name),
      local_assign_constructs()
    )
  }
  return(entry)
}
