# The lint check of check_package().

# The functions that no package may call, and what to use instead.
shared_undesirable <- c(
  sapply = "use vapply(), which pins the return type",
  setwd = "use the paths org::project gives you",
  attach = "never; it hides where a name came from",
  saveRDS = "use qs2::qs_save()",
  readRDS = "use qs2::qs_read()"
)

# Stops when a package of `want`, a vector of versions named by the package, is
# not installed with exactly that version.
check_versions <- function(want) {
  got <- vapply(
    names(want),
    function(p) {
      return(tryCatch(
        as.character(utils::packageVersion(p)),
        error = function(e) return("not installed")
      ))
    },
    character(1)
  )
  if (!identical(unname(got), as.character(want))) {
    stop(
      "The lint check needs ",
      paste(names(want), want, collapse = " and "),
      ". This computer has ",
      paste(names(got), got, collapse = " and "),
      ".",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The findings of lintr in the files `files`, and the faults of the entries of
# lint_allowlist and undesirable_functions.
check_lint <- function(files, max_cyclocomp, allowlist, undesirable) {
  limit <- suppressWarnings(as.integer(max_cyclocomp))
  if (length(limit) != 1 || is.na(limit)) {
    stop(
      "max_cyclocomp must be one whole number. It arrived as: ",
      max_cyclocomp,
      call. = FALSE
    )
  }
  banned <- undesirable_list(undesirable)
  linters <- package_linters(limit, banned$fun)
  found <- do.call(rbind, lapply(files, lint_file, linters = linters))

  malformed <- !grepl("^[^:]+:[A-Za-z0-9._]+$", allowlist)
  stale_file <- !malformed & !sub(":[^:]*$", "", allowlist) %in% files
  # recycle0 = TRUE, or paste0() returns ":" for a package with no lints.
  key <- paste0(found$file, ":", found$linter, recycle0 = TRUE)
  unused <- !malformed & !stale_file & !allowlist %in% key
  over <- found[!key %in% allowlist, , drop = FALSE]
  cat("Linted ", length(files), " files. ", sep = "")
  cat(
    "The linters are ",
    paste(names(linters), collapse = ", "),
    ".\n",
    sep = ""
  )
  return(c(
    banned$faults,
    entry_faults(allowlist[malformed], "is not <path>:<linter>."),
    entry_faults(allowlist[stale_file], "names no code file. Remove it."),
    entry_faults(allowlist[unused], "accepts no lint. Remove it."),
    paste0(
      over$file,
      ":",
      over$line,
      "  ",
      over$linter,
      "  ",
      over$message,
      recycle0 = TRUE
    )
  ))
}

entry_faults <- function(entries, fault) {
  return(paste0("lint_allowlist: ", entries, " ", fault, recycle0 = TRUE))
}

# The shared list with the entries of undesirable_functions, and the faults of
# these entries. An entry cannot change a rule of the shared list.
undesirable_list <- function(entries) {
  ok <- grepl("^[A-Za-z.][A-Za-z0-9._]*:\\s*\\S", entries)
  fn <- sub(":.*$", "", entries)
  clash <- ok & (fn %in% names(shared_undesirable) | duplicated(fn))
  text <- trimws(sub("^[^:]*:", "", entries))
  use <- ok & !clash
  return(list(
    fun = c(shared_undesirable, stats::setNames(text[use], fn[use])),
    faults = paste0(
      "undesirable_functions: ",
      entries,
      ifelse(
        ok,
        " names a function that is in the list already.",
        " is not <function>: <what to use instead>."
      ),
      recycle0 = TRUE
    )[!use]
  ))
}

# The lints of one file, or NULL.
lint_file <- function(file, linters) {
  # parse_settings = FALSE, so a .lintr file in a package cannot weaken the
  # check.
  l <- lintr::lint(file, linters = linters, parse_settings = FALSE)
  l <- keep_comment_blocks(l, file)
  if (length(l) == 0) {
    return(NULL)
  }
  # The path of the selection, because lintr returns an absolute path, and an
  # entry of lint_allowlist starts at the package folder.
  return(data.frame(
    file = file,
    line = vapply(l, function(x) return(x$line_number), integer(1)),
    linter = vapply(l, function(x) return(x$linter), character(1)),
    message = vapply(l, function(x) return(x$message), character(1)),
    stringsAsFactors = FALSE
  ))
}

# An explicit list, never lintr::default_linters. A lintr release adds new
# default linters, and a package that did not change would then fail.
package_linters <- function(max_cyclocomp, undesirable) {
  return(list(
    cyclocomp_linter = r6_cyclocomp_linter(max_cyclocomp),
    seq_linter = lintr::seq_linter(),
    vector_logic_linter = lintr::vector_logic_linter(),
    T_and_F_symbol_linter = lintr::T_and_F_symbol_linter(),
    condition_call_linter = lintr::condition_call_linter(),
    # The house style is an explicit return().
    return_linter = lintr::return_linter(return_style = "explicit"),
    undesirable_function_linter = lintr::undesirable_function_linter(
      fun = undesirable
    ),
    # Code that never runs, such as a line after return().
    unreachable_linter = unreachable_linter(),
    # A block of code in comments. Git keeps the old version.
    commented_code_linter = lintr::commented_code_linter(),
    # Mistakes that run without an error and give a wrong answer.
    equals_na_linter = lintr::equals_na_linter(),
    duplicate_argument_linter = lintr::duplicate_argument_linter(),
    sprintf_linter = lintr::sprintf_linter(),
    class_equals_linter = lintr::class_equals_linter(),
    length_test_linter = lintr::length_test_linter(),
    list_comparison_linter = lintr::list_comparison_linter()
  ))
}

# lintr::cyclocomp_linter() scores each top-level expression, so it adds up
# every method of an R6Class() call. This one scores each method on its own, and
# then what is left of the class. Every other expression goes to lintr
# unchanged. The name stays cyclocomp_linter, so an entry of lint_allowlist
# keeps its form.
r6_cyclocomp_linter <- function(limit) {
  lintr_linter <- lintr::cyclocomp_linter(limit)
  return(lintr::Linter(
    linter_level = "expression",
    function(source_expression) {
      r6 <- r6_class_call(source_expression$content)
      if (is.null(r6)) {
        return(lintr_linter(source_expression))
      }
      return(r6_lints(r6, source_expression, limit))
    }
  ))
}

# TRUE when `x` calls the function `name`, also as R6::name.
is_call_to <- function(x, name) {
  return(
    is.call(x) &&
      any(vapply(
        list(as.name(name), call("::", as.name("R6"), as.name(name))),
        identical,
        logical(1),
        x[[1]]
      ))
  )
}

# The call of R6Class() in the text of a top-level expression, alone or on the
# right of an assignment, or NULL.
r6_class_call <- function(text) {
  e <- tryCatch(
    parse(text = text, keep.source = TRUE)[[1]],
    error = function(e) return(NULL)
  )
  if (
    is.call(e) &&
      (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("=")))
  ) {
    e <- e[[3]]
  }
  if (!is_call_to(e, "R6Class")) {
    return(NULL)
  }
  return(e)
}

# The lints of the methods of the R6Class() call `r6`, and of the rest of it.
r6_lints <- function(r6, source_expression, limit) {
  lints <- list()
  for (section in intersect(c("public", "private", "active"), names(r6))) {
    members <- r6[[section]]
    if (!is_call_to(members, "list")) {
      next
    }
    for (i in seq_along(members)[-1]) {
      if (is_call_to(members[[i]], "function")) {
        method <- members[[i]]
        lints <- c(
          lints,
          complexity_lint(
            method,
            paste0("method ", names(members)[i], "()"),
            as.integer(method[[4]])[1],
            source_expression,
            limit
          )
        )
        members[[i]] <- 0
      }
    }
    r6[[section]] <- members
  }
  rest <- "the R6Class() call outside its methods"
  return(c(lints, complexity_lint(r6, rest, 1L, source_expression, limit)))
}

# A list with one lint when the expression `x` scores more than `limit`, or
# NULL. `line` is its line in the source expression.
complexity_lint <- function(x, what, line, source_expression, limit) {
  score <- cyclocomp::cyclocomp(x)
  if (score <= limit) {
    return(NULL)
  }
  line <- line + source_expression$line - 1L
  return(list(lintr::Lint(
    filename = source_expression$filename,
    line_number = line,
    type = "style",
    message = paste0(
      "Reduce the cyclomatic complexity of ",
      what,
      " from ",
      score,
      " to at most ",
      limit,
      "."
    ),
    line = source_expression$lines[[as.character(line)]]
  )))
}

# lintr::unreachable_code_linter() also reports stop() or return() as an
# argument, such as the last arm of switch(), which does run. This one reports
# only a line of a { } block that follows return(), stop(), break or next in
# that block.
unreachable_linter <- function() {
  return(lintr::Linter(
    linter_level = "expression",
    function(source_expression) {
      nodes <- xml2::xml_find_all(
        source_expression$xml_parsed_content,
        paste0(
          "//OP-LEFT-BRACE/following-sibling::expr[",
          "expr[1]/SYMBOL_FUNCTION_CALL[text() = 'return' or text() = 'stop']",
          " or BREAK or NEXT]",
          "/following-sibling::*[not(self::COMMENT or self::OP-SEMICOLON",
          " or self::OP-RIGHT-BRACE)][1]"
        )
      )
      return(lintr::xml_nodes_to_lints(
        nodes,
        source_expression = source_expression,
        lint_message = "This code never runs. Remove it."
      ))
    }
  ))
}

# lintr::commented_code_linter() also reports a formula, a file name or one line
# of advice. A dead block is long, so only a run of comment lines with 5 or more
# reported lines counts.
keep_comment_blocks <- function(l, file) {
  is_comment <- grepl("^\\s*#", readLines(file, warn = FALSE))
  block <- cumsum(!is_comment)
  hit <- vapply(
    l,
    function(x) return(x$linter == "commented_code_linter"),
    logical(1)
  )
  of <- block[vapply(l, function(x) return(x$line_number), integer(1))]
  count <- table(of[hit])
  first <- hit & !duplicated(ifelse(hit, of, -seq_along(of)))
  long <- as.integer(names(count)[count >= 5])
  return(l[!hit | (first & of %in% long)])
}
