# The rule no_absolute_paths.

# TRUE for each string of `x` that is an absolute path:
# - "/" and a name of letters, digits, ".", "_" or "-" that starts with a
#   letter or "_", and then "/" again, for example "/home/a" or "/data/",
# - "~/" or "~\", the home folder,
# - a drive letter, ":" and "/" or "\", for example "C:/", "C:\" or "N:/",
# - two "\" and a letter or a digit, the start of a UNC path such as
#   "\\server\share".
# A lone "/" or "~", a regular expression such as "/$" or "/.*$", a URL, a
# format such as "%s/%s" or "%Y/%m/%d", a fraction such as "1/2", and a
# relative path such as "data/x.csv", "./x" or "../x" are not.
is_absolute_path <- function(x) {
  return(
    grepl("^/[A-Za-z_][A-Za-z0-9._-]*/", x) |
      grepl("^~[/\\\\]", x) |
      grepl("^[A-Za-z]:[/\\\\]", x) |
      grepl("^\\\\\\\\[A-Za-z0-9]", x)
  )
}

# The rule no_absolute_paths: no string constant of a file of files$code, in
# radix order, is an absolute path, see is_absolute_path(), and no call of
# file.path() or fs::path() starts from a string constant. The arguments of
# a call of `exempt_calls` are exempt. `exempt_calls` is a named character
# vector: each value is a function, and its name is the package that the
# call names with `::`. A call without the package is not exempt. A file
# that R cannot parse fails loc_per_file, so this rule skips it.
rule_no_absolute_paths <- function(path, files, exempt_calls = character(0)) {
  rule <- "no_absolute_paths"
  check_exempt_calls(exempt_calls)
  out <- list()
  for (f in sort(files$code, method = "radix")) {
    hits <- absolute_path_hits(file.path(path, f), exempt_calls)
    if (nrow(hits) > 0) {
      out[[f]] <- finding_rows(
        rule,
        "FAIL",
        rep(f, nrow(hits)),
        paste0(f, ":", hits$line, ": ", hits$shown)
      )
    }
  }
  return(bind_findings(out))
}

# The string constants of the file `file` that are absolute paths, outside
# the arguments of the calls of `exempt_calls`, as a data.frame with the
# columns `line` and `shown`, the string in quotes cut at 40 characters, in
# the order of the file. The parse data finds them, so a comment does not
# count. A string that the parse data shortens, one of more than 1000 bytes,
# is skipped. Empty for a file that R cannot parse.
absolute_path_hits <- function(file, exempt_calls) {
  none <- data.frame(line = integer(0), shown = character(0))
  exprs <- parse_or_null(file, keep_source = TRUE)
  tokens <- utils::getParseData(exprs)
  if (is.null(tokens) || nrow(tokens) == 0) {
    return(none)
  }
  tokens <- tokens[order(tokens$line1, tokens$col1), , drop = FALSE]
  strings <- tokens[tokens$token == "STR_CONST", , drop = FALSE]
  values <- vapply(strings$text, string_value, character(1), USE.NAMES = FALSE)
  hit <- !is.na(values) & is_absolute_path(values)
  exempt <- exempt_call_ids(tokens, exempt_calls)
  parents <- stats::setNames(tokens$parent, tokens$id)
  inside <- vapply(
    strings$id,
    function(id) return(has_ancestor(id, parents, exempt)),
    logical(1)
  )
  hit <- hit & !inside
  found <- rbind(
    data.frame(
      line = strings$line1[hit],
      col = strings$col1[hit],
      shown = vapply(values[hit], shown_string, character(1), USE.NAMES = FALSE)
    ),
    literal_path_calls(tokens, exempt, parents)
  )
  found <- found[order(found$line, found$col), , drop = FALSE]
  return(data.frame(line = found$line, shown = found$shown))
}

# The calls of file.path(), base::file.path() and fs::path() in the parse
# data `tokens` whose first argument is a string constant, outside the
# calls `exempt`, as a data.frame with `line`, `col` and `shown`, such as
# file.path("data", ...). Such a path is absolute, or it depends on the
# working directory.
literal_path_calls <- function(tokens, exempt, parents) {
  out <- list(data.frame(
    line = integer(0),
    col = integer(0),
    shown = character(0)
  ))
  rows <- which(
    tokens$token == "SYMBOL_FUNCTION_CALL" &
      tokens$text %in% c("file.path", "path")
  )
  for (i in rows) {
    pkg <- call_package(tokens, i)
    call_id <- tokens$parent[match(tokens$parent[i], tokens$id)]
    if (
      !is_path_call(tokens$text[i], pkg) ||
        has_ancestor(call_id, parents, exempt)
    ) {
      next
    }
    value <- first_string_argument(tokens, call_id)
    if (is.na(value)) {
      next
    }
    row <- match(call_id, tokens$id)
    name <- if (is.na(pkg)) {
      tokens$text[i]
    } else {
      paste0(pkg, "::", tokens$text[i])
    }
    out[[length(out) + 1]] <- data.frame(
      line = tokens$line1[row],
      col = tokens$col1[row],
      shown = paste0(name, "(", shown_string(value), ", ...)")
    )
  }
  return(do.call(rbind, out))
}

# TRUE for the function `name` of the package `pkg`, NA without one, when it
# is file.path() of base or path() of fs.
is_path_call <- function(name, pkg) {
  if (name == "file.path") {
    return(is.na(pkg) || pkg == "base")
  }
  return(identical(pkg, "fs"))
}

# The value of the first path argument of the call `call_id` of the parse
# data `tokens` when it is one string constant, or NA. The argument `fsep`
# is no part of the path, so it does not count.
first_string_argument <- function(tokens, call_id) {
  kids <- tokens[tokens$parent == call_id, , drop = FALSE]
  kids <- kids[order(kids$line1, kids$col1), , drop = FALSE]
  kids <- kids[-seq_len(which(kids$token == "'('")[1]), , drop = FALSE]
  group <- cumsum(kids$token == "','")
  for (g in unique(group)) {
    part <- kids[group == g & !kids$token %in% c("','", "')'"), , drop = FALSE]
    if (
      nrow(part) == 0 ||
        identical(part$text[part$token == "SYMBOL_SUB"], "fsep")
    ) {
      next
    }
    value <- part[part$token == "expr", , drop = FALSE]
    inner <- tokens[tokens$parent %in% value$id, , drop = FALSE]
    if (nrow(value) != 1 || nrow(inner) != 1 || inner$token != "STR_CONST") {
      return(NA_character_)
    }
    return(string_value(inner$text))
  }
  return(NA_character_)
}

# The value of the string constant `text` as the parser read it, or NA when
# it is not one string, for example a long string that the parse data
# shortens.
string_value <- function(text) {
  value <- tryCatch(str2lang(text), error = function(e) return(NULL))
  if (!is_one_string(value)) {
    return(NA_character_)
  }
  return(value)
}

# The string `x` in double quotes, cut at 40 characters, with "..." after
# the quotes when it is cut.
shown_string <- function(x) {
  if (nchar(x) <= 40) {
    return(encodeString(x, quote = "\""))
  }
  return(paste0(encodeString(substr(x, 1, 40), quote = "\""), "..."))
}

# The ids of the parse data `tokens` of each call of `exempt_calls`, each
# with the package of its name. The name of the function and its package
# share a parent, the expression <package>::<name>, and the parent of that
# is the call.
exempt_call_ids <- function(tokens, exempt_calls) {
  rows <- which(
    tokens$token == "SYMBOL_FUNCTION_CALL" & tokens$text %in% exempt_calls
  )
  rows <- rows[vapply(
    rows,
    function(i) {
      pkg <- call_package(tokens, i)
      return(
        !is.na(pkg) &&
          any(exempt_calls == tokens$text[i] & names(exempt_calls) == pkg)
      )
    },
    logical(1)
  )]
  inner <- tokens$parent[rows]
  return(tokens$parent[match(inner, tokens$id)])
}

# TRUE when one of the ids `ids` is an ancestor of the token `id`, with the
# parent of each token in `parents`, named by the id.
has_ancestor <- function(id, parents, ids) {
  if (length(ids) == 0) {
    return(FALSE)
  }
  up <- parents[[as.character(id)]]
  while (up > 0) {
    if (up %in% ids) {
      return(TRUE)
    }
    up <- parents[[as.character(up)]]
  }
  return(FALSE)
}

# The check of the argument exempt_calls of no_absolute_paths: a character
# vector with a package name for each function.
check_exempt_calls <- function(exempt_calls) {
  ok <- is.character(exempt_calls) &&
    !anyNA(exempt_calls) &&
    (length(exempt_calls) == 0 ||
      (!is.null(names(exempt_calls)) && all(nzchar(names(exempt_calls)))))
  if (!ok) {
    stop(
      "exempt_calls MUST be a character vector of functions, each named by ",
      "its package, such as c(utils = \"read.csv\").",
      call. = FALSE
    )
  }
  return(invisible(exempt_calls))
}
