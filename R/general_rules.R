#' The general rules of checkit
#'
#' `general_rules()` returns the registry of the rules of checkit that apply
#' to any project. The argument `texts` replaces the texts of named rules, so
#' that another package can give its own words.
#'
#' Each rule reads the files that the scope gives, see the argument `scope`
#' of [folder_findings()]. Each rule parses each file and runs no code of it.
#' - `loc_per_file`, parameter `limit`: each file of `files$code` has at
#'   most `limit` code lines, as `org::loc_per_file()` counts them. A file
#'   that R cannot parse is a FAIL.
#' - `cyclomatic_complexity`, parameter `limit`: each function that a
#'   top-level assignment of a file of `files$code` defines scores at most
#'   `limit`, as `cyclocomp::cyclocomp()` scores it. A function in a `list()`
#'   of a top-level assignment counts too.
#' - `comment_share`, parameter `limit`: in each file of
#'   `files$scripts_sorted`, the comment lines are at most the share `limit`
#'   of the lines that are not blank. `limit` is from 0 to 1. A section
#'   marker such as `# Part 1 ----` is not a comment line.
#' - `no_environment_variables`: no file of `files$scripts` calls or names
#'   `Sys.getenv` or `Sys.setenv`.
#' - `no_local_assign`, parameter `forbid`: no file of `files$code` uses a
#'   construct of `forbid`. The constructs are `local()`, `assign()`,
#'   `delayedAssign()`, `assignInNamespace()`, `assignInMyNamespace()`,
#'   `<<-` and `->>`.
#' - `no_escape_hatches`: no file of `files$scripts_sorted` calls
#'   `suppressWarnings()`, `suppressMessages()`, `try()`, `tryCatch()` or
#'   `withCallingHandlers()`.
#' - `no_absolute_paths`, text argument `exempt_calls`: no string of a file
#'   of `files$code` is an absolute path. No call of `file.path()` or
#'   `fs::path()` in these files starts from a string. The arguments of a
#'   call of `exempt_calls` are exempt.
#'
#' A text argument is an argument of the function of a rule that has a
#' default value. The rule functions are internal, and
#' `general_rules()[[name]]$fn` gives each one.
#'
#' @param texts A list named by the names of rules. Each element is a named
#'   list with one or more of `pass_detail`, `fix` and the text arguments of
#'   that rule. `pass_detail` and `fix` replace those of the rule, see
#'   [rule()]. A text argument replaces the default value of that argument of
#'   the function of the rule. The one text argument is `exempt_calls` of
#'   `no_absolute_paths`, a character vector of functions. The name of each
#'   function is the package that the call names with `::`, such as
#'   `c(utils = "read.csv")`. The default of `exempt_calls` is empty. The
#'   rule stops when it runs with a function that has no package name.
#' @return A named list of [rule()] entries.
#' @examples
#' names(checkit::general_rules())
#' own <- checkit::general_rules(list(
#'   no_absolute_paths = list(
#'     fix = "build each path from the folder argument",
#'     exempt_calls = c(utils = "read.csv")
#'   )
#' ))
#' own$no_absolute_paths$fix
#' @family runner
#' @export
general_rules <- function(texts = list()) {
  rules <- list(
    loc_per_file = rule(
      rule_loc_per_file,
      function(entry) {
        return(paste0(
          "no .R file has more than ",
          entry$limit,
          " code lines"
        ))
      },
      "split the file into smaller files",
      check_params = check_limit_count
    ),
    cyclomatic_complexity = rule(
      rule_cyclomatic_complexity,
      function(entry) {
        return(paste0(
          "no function of an .R file has a cyclomatic complexity above ",
          entry$limit
        ))
      },
      "split the function into smaller functions",
      check_params = check_limit_count
    ),
    comment_share = rule(
      rule_comment_share,
      function(entry) {
        return(paste0(
          "no .R file has more than ",
          percent_text(entry$limit),
          " comment lines"
        ))
      },
      "move the explanation to README.md (why) or CHANGELOG.md (what changed)",
      check_params = check_limit_share
    ),
    no_environment_variables = rule(
      rule_no_environment_variables,
      "no .R file calls Sys.getenv or Sys.setenv",
      "pass the value as an argument of a function"
    ),
    no_local_assign = rule(
      rule_no_local_assign,
      function(entry) return(local_assign_pass_detail(entry$forbid)),
      "return the value from a function, and assign it with <- where it is used",
      check_params = check_forbid_constructs
    ),
    no_escape_hatches = rule(
      rule_no_escape_hatches,
      paste(
        "no .R file calls",
        or_list(paste0(names(escape_hatch_calls), "()"))
      ),
      paste(
        "remove the call and let the warning or the error show, or allow the",
        "path in the config file with a reason in a comment"
      )
    ),
    no_absolute_paths = rule(
      rule_no_absolute_paths,
      "no .R file has an absolute path or a file.path() from a string",
      "build each path from a folder that an argument of a function gives"
    )
  )
  return(apply_texts(rules, texts))
}

# The registry `rules` with the texts `texts` in place, see general_rules().
apply_texts <- function(rules, texts) {
  if (!is.list(texts) || (length(texts) > 0 && is.null(names(texts)))) {
    stop("texts MUST be a list named by the names of rules.", call. = FALSE)
  }
  for (name in names(texts)) {
    if (!name %in% names(rules)) {
      stop(
        "texts names ",
        name,
        ", which is not a general rule.",
        call. = FALSE
      )
    }
    rules[[name]] <- rule_with_texts(rules[[name]], texts[[name]], name)
  }
  return(rules)
}

# The rule `def`, named `name`, with the texts `text` in place.
rule_with_texts <- function(def, text, name) {
  fn <- def$fn
  args <- formals(fn)
  open <- names(args)[
    !vapply(
      args,
      function(a) return(identical(a, quote(expr = ))),
      logical(1)
    )
  ]
  known <- c("pass_detail", "fix", open)
  if (!is.list(text) || is.null(names(text)) || !all(names(text) %in% known)) {
    stop(
      "texts: ",
      name,
      " MUST be a named list of: ",
      paste(known, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  for (arg in intersect(names(text), open)) {
    formals(fn)[arg] <- list(text[[arg]])
  }
  return(rule(
    fn,
    if ("pass_detail" %in% names(text)) text$pass_detail else def$pass_detail,
    if ("fix" %in% names(text)) text$fix else def$fix,
    check_params = def$check_params,
    locked_reason = def$locked_reason
  ))
}
