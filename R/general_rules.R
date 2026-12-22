#' The general rules of checkit
#'
#' `general_rules()` returns the registry of the rules of checkit that apply
#' to any project. The argument `texts` replaces the texts of named rules, so
#' that another package can give its own words.
#'
#' Each rule reads the files that the scope gives, see the argument `scope`
#' of [folder_findings()] and [default_scope()]. Each rule parses each file
#' and runs no code of it. The 12 rules, in the order of the registry:
#' - `rule_set_pinned`: each package of the key `packages` of the rule set
#'   of the project is installed, at its minimum version or newer. The key
#'   maps the name of each package to its minimum version, such as
#'   `packages: {checkit: 2026.12.3}`. Each FAIL has the path `""`.
#' - `lower_case_names`: no path of `files$entries` has a capital letter in
#'   its name. The extension of a file does not count, and the paths of
#'   `files$exempt_paths` pass.
#' - `frozen_versions_unchanged`, text argument `writer`: each manifest of
#'   `files$frozen` matches the files that it covers. A required manifest
#'   that is absent is a FAIL. So is a manifest line that is not
#'   `"<md5>  <path>"`, and each file that changed, was removed or was added
#'   after the manifest was written. The details name `writer`, the function
#'   that writes a manifest. The default of `writer` is
#'   `"checkit::freeze()"`.
#' - `changelog_with_code`: in a git repository, each uncommitted change to a
#'   path that the regular expression `files$changelog_code` matches comes
#'   with a change to `CHANGELOG.md`. Outside git it passes.
#' - `gitexclude_not_tracked`, text argument `holds`: git tracks no path
#'   with `gitexclude` in its name. `holds` ends the FAIL detail and tells
#'   what such a path holds. Outside git it passes. A rule set SHOULD lock
#'   it, and its `locked_reason` tells why.
#' - `loc_per_file`, parameters `limit` and `except`: each file of `files$code`
#'   has at most `limit` code lines, as `org::loc_per_file()` counts them. A file
#'   whose path is in `except` can have more. A file that R cannot parse is a
#'   FAIL, also when `except` names it.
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
#' `general_rules()[[name]]$fn` gives each one. The function of
#' `rule_set_pinned` has the argument `packages`, and the runner gives it the
#' key `packages` of the rule set.
#'
#' @param texts A list named by the names of rules. Each element is a named
#'   list with one or more of `pass_detail`, `fix`, `locked_reason` and the
#'   text arguments of that rule. `pass_detail`, `fix` and `locked_reason`
#'   replace those of the rule, see [rule()]. A text argument replaces the
#'   default value of that argument of the function of the rule. There are
#'   three text arguments:
#'   - `exempt_calls` of `no_absolute_paths`, a character vector of
#'     functions. The name of each function is the package that the call
#'     names with `::`, such as `c(utils = "read.csv")`. The default is
#'     empty. The rule stops when it runs with a function that has no
#'     package name.
#'   - `writer` of `frozen_versions_unchanged`, one string.
#'   - `holds` of `gitexclude_not_tracked`, one string. The default is
#'     `"data that git MUST NOT track"`.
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
  rules <- compose_rules(file_rules(), code_rules())
  return(apply_texts(rules, texts))
}

# The rules of general_rules() that read the rule set, the names of the
# files and git.
file_rules <- function() {
  return(list(
    rule_set_pinned = rule(
      rule_rule_set_pinned,
      paste(
        "each package of the rule set is installed at its minimum version",
        "or newer"
      ),
      "install the package at the version that the rule set names, or newer"
    ),
    lower_case_names = rule(
      rule_lower_case_names,
      "no capital letter in a name",
      "rename it in lower case"
    ),
    frozen_versions_unchanged = rule(
      rule_frozen_versions_unchanged,
      paste(
        "no file of a frozen manifest changed, came or went after",
        "checkit::freeze()"
      ),
      paste(
        "put the files back as they were, or run checkit::freeze() again to",
        "record the change as intended"
      )
    ),
    changelog_with_code = rule(
      rule_changelog_with_code,
      "every uncommitted change to the code comes with a change to CHANGELOG.md",
      "add what changed and why to CHANGELOG.md"
    ),
    gitexclude_not_tracked = rule(
      rule_gitexclude_not_tracked,
      "git tracks no path with gitexclude in its name",
      paste(
        "remove the path from git with git rm --cached, and add the line",
        "*gitexclude* to .gitignore"
      ),
      locked_reason = "It keeps the paths with gitexclude in their name out of git."
    )
  ))
}

# The rules of general_rules() that read code.
code_rules <- function() {
  return(list(
    loc_per_file = rule(
      rule_loc_per_file,
      function(entry) {
        return(paste0(
          "no .R file has more than ",
          entry$limit,
          " code lines",
          if (length(entry$except) > 0) {
            paste0(
              ", other than ",
              paste(unlist(entry$except), collapse = ", ")
            )
          }
        ))
      },
      "split the file into smaller files",
      check_params = check_loc_params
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
  ))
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
  known <- c("pass_detail", "fix", "locked_reason", open)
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
    locked_reason = if ("locked_reason" %in% names(text)) {
      text$locked_reason
    } else {
      def$locked_reason
    }
  ))
}
