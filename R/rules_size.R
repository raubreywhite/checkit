# The rules loc_per_file and cyclomatic_complexity: the size of each .R file
# of files$code and of each function in it. Each rule parses each file and
# runs no code of it.

# The rule loc_per_file: a FAIL for each file of files$code, in the order of
# files$code, with more than `limit` code lines as org::loc_per_file() counts
# them, and for each file that R cannot parse. A path of `except` can have any
# number of lines, and it still fails when R cannot parse it, because the other
# rules leave that to this rule. `except` has no default value, because an argument
# with one is a text argument of general_rules().
rule_loc_per_file <- function(path, files, limit, except) {
  rule <- "loc_per_file"
  except <- if (missing(except)) character(0) else unlist(except)
  out <- list()
  for (f in files$code) {
    n <- tryCatch(
      org::loc_per_file(file.path(path, f)),
      error = function(e) return(NA_integer_)
    )
    if (is.na(n)) {
      out[[f]] <- finding_rows(
        rule,
        "FAIL",
        f,
        paste0(f, ": R cannot parse it")
      )
    } else if (n > limit && !f %in% except) {
      out[[f]] <- finding_rows(
        rule,
        "FAIL",
        f,
        paste0(f, ": ", n, " code lines, more than ", limit)
      )
    }
  }
  return(bind_findings(out))
}

# The rule cyclomatic_complexity: each function that a top-level assignment
# of a file of files$code defines, also a function in a list of a top-level
# assignment, scores at most `limit`. The files are in radix order, and the
# functions of one file are in decreasing order of their score. A function
# inside another function counts toward that function, as in cyclocomp. A
# file that R cannot parse fails loc_per_file, so this rule skips it.
rule_cyclomatic_complexity <- function(path, files, limit) {
  rule <- "cyclomatic_complexity"
  out <- list()
  for (f in sort(files$code, method = "radix")) {
    scores <- function_scores(file.path(path, f))
    scores <- sort(scores[scores > limit], decreasing = TRUE)
    if (length(scores) > 0) {
      out[[f]] <- finding_rows(
        rule,
        "FAIL",
        rep(f, length(scores)),
        paste0(
          f,
          ": ",
          names(scores),
          " scores ",
          scores,
          " (limit ",
          limit,
          ")"
        )
      )
    }
  }
  return(bind_findings(out))
}

# The expressions of the file `file`, or NULL when R cannot parse it.
parse_or_null <- function(file, keep_source = FALSE) {
  return(tryCatch(
    parse(file, keep.source = keep_source),
    error = function(e) return(NULL)
  ))
}

# The cyclomatic complexity of each function of the file `file`, named by
# the function: each top-level assignment of a function, and each function
# in a list() of a top-level assignment, named <list>$<element>. cyclocomp
# scores the parsed expression, as lintr's cyclocomp_linter() does, so no
# code of the file runs. Empty for a file that R cannot parse.
function_scores <- function(file) {
  exprs <- parse_or_null(file)
  out <- integer(0)
  for (i in seq_along(exprs)) {
    e <- exprs[[i]]
    if (is_function_assignment(e)) {
      out[[as.character(e[[2]])]] <- cyclocomp::cyclocomp(exprs[i])
    } else if (is_list_assignment(e)) {
      out <- c(out, list_scores(e))
    }
  }
  return(out)
}

# The cyclomatic complexity of each function in the list() that `e`
# assigns, named <list>$<element>.
list_scores <- function(e) {
  parts <- as.list(e[[3]])[-1]
  out <- integer(0)
  for (k in which(nzchar(names(parts)))) {
    value <- parts[[k]]
    if (is.call(value) && identical(value[[1]], as.name("function"))) {
      name <- paste0(as.character(e[[2]]), "$", names(parts)[k])
      out[[name]] <- cyclocomp::cyclocomp(as.expression(list(value)))
    }
  }
  return(out)
}

# TRUE when `e` assigns to a name with <-, = or <<-.
is_name_assignment <- function(e) {
  if (!is.call(e) || length(e) != 3 || !is.symbol(e[[1]])) {
    return(FALSE)
  }
  return(as.character(e[[1]]) %in% c("<-", "=", "<<-") && is.symbol(e[[2]]))
}

# TRUE when `e` assigns a function to a name.
is_function_assignment <- function(e) {
  if (!is_name_assignment(e)) {
    return(FALSE)
  }
  value <- e[[3]]
  return(is.call(value) && identical(value[[1]], as.name("function")))
}

# TRUE when `e` assigns a call of list() with named arguments to a name.
is_list_assignment <- function(e) {
  if (!is_name_assignment(e)) {
    return(FALSE)
  }
  value <- e[[3]]
  return(
    is.call(value) &&
      identical(value[[1]], as.name("list")) &&
      !is.null(names(value))
  )
}

# The check of the parameter limit of loc_per_file and
# cyclomatic_complexity: a whole number of 1 or more.
check_limit_count <- function(entry, name, config) {
  if ("limit" %in% names(entry)) {
    entry$limit <- check_count_param(
      entry$limit,
      paste0(config, ": rules: ", name)
    )
  }
  return(entry)
}

# The check of the parameters of loc_per_file: limit as in check_limit_count(), and
# except, a sequence of paths. A path that is no string stops, because it would
# match no file.
check_loc_params <- function(entry, name, config) {
  entry <- check_limit_count(entry, name, config)
  if ("except" %in% names(entry)) {
    paths <- entry$except
    ok <- (is.character(paths) || is.list(paths)) &&
      is.null(names(paths)) &&
      all(vapply(paths, is_one_string, logical(1)))
    if (!ok) {
      stop(
        config,
        ": rules: ",
        name,
        ": except MUST be a sequence of paths, such as [R/long.R].",
        call. = FALSE
      )
    }
    entry$except <- as.character(unlist(paths))
  }
  return(entry)
}

# The check of the parameter limit of comment_share: a share from 0 to 1.
check_limit_share <- function(entry, name, config) {
  if ("limit" %in% names(entry)) {
    entry$limit <- check_share_param(
      entry$limit,
      paste0(config, ": rules: ", name)
    )
  }
  return(entry)
}
