# The runner: folder_findings(), folder_report() and check_folder().

#' The findings of the rules for a project folder
#'
#' `folder_findings()` reads the config file of the folder `path`. It runs
#' each rule of the registry `rules` that the rule set of the config file
#' has, and returns the findings. It does not print and does not quit.
#'
#' The config file holds four keys:
#' - `extends` names a rule set, a file `<set>.yml` in the folder `sets`.
#'   The set gives each rule a level, `fail`, `warn` or `off`, and its
#'   parameters. A rule that the registry has and the set does not have does
#'   not run and gives no line.
#' - `rules` changes the level or a parameter of a rule in the entry of the
#'   set. A sequence or a scalar replaces the value of the set whole. A map
#'   changes its keys and keeps the other keys of the set. A short form such
#'   as `name: warn` changes the level only. The set marks a locked rule
#'   with `locked: true`, and the config file cannot change its level.
#' - `allow` lists paths for each rule. A path covers the findings with that
#'   path and with each path under it. A covered finding is WARN, with
#'   `(allowed)` at the end of its detail. A path that covers no finding is a
#'   WARN of the rule `allow`. The config file cannot allow a path for a
#'   locked rule.
#' - `ignore` lists top-level folders that no rule reads, other than the
#'   locked rules.
#'
#' The config reader stops before any rule runs on an error in the config
#' file, with a message that names the key.
#'
#' @param path The project folder.
#' @param config The name of the config file in `path`.
#' A rule set MAY hold the key `packages`, a map from the name of a package
#' to its minimum version. It is not a rule. The runner gives it to each rule
#' function that has the argument `packages`, such as the function of
#' `rule_set_pinned`.
#'
#' @param rules The registry: a named list of [rule()] entries, such as
#'   [compose_rules()] gives. The default is [general_rules()].
#' @param sets The folder of the rule sets. The default is the folder
#'   `rules` of checkit.
#' @param scope A function `scope(path, ignore)` that returns the named list
#'   `files` that each rule function gets. `ignore` holds the folders of the
#'   key `ignore` for a rule that is not locked, and is empty for a locked
#'   rule. The default is [default_scope()].
#' @param messages The texts of the config messages, a named list as
#'   [checkit_messages()] gives.
#' @param set_pattern A regular expression that each name of a rule set
#'   matches. Its three groups are the year, the month and the day of the
#'   set.
#' @param reserved_ignore A function of the name of the set of the project
#'   that returns regular expressions. An entry of `ignore` that one of them
#'   matches is an error.
#' @param reserved_rules A named character vector. Each name is a name that
#'   the keys `rules` and `allow` MUST NOT hold. The error is
#'   `"<config>: <key>: <name> <value>"`, so each value is the rest of the
#'   message.
#' @return A data.frame of the findings with the columns `rule`, `status`,
#'   `path` and `detail`. It has one row for each finding. A rule that runs
#'   and finds nothing has one PASS row, and a rule that is off has one OFF
#'   row. A SKIP row of a rule stays SKIP at the levels `fail` and `warn`,
#'   and the key `allow` does not change it. The detail of each WARN and
#'   FAIL ends with `". Fix: <fix>."`. The detail of a SKIP has no fix.
#' @examples
#' home <- file.path(tempdir(), "checkit_findings_example")
#' dir.create(file.path(home, "rules"), recursive = TRUE)
#' writeLines("no_capitals: fail", file.path(home, "rules", "demo_2026_01_01.yml"))
#' writeLines("extends: demo_2026_01_01", file.path(home, "demo.yml"))
#' writeLines("x", file.path(home, "Notes.txt"))
#' no_capitals <- checkit::rule(
#'   fn = function(path, files) {
#'     bad <- files$entries[grepl("[A-Z]", basename(files$entries))]
#'     return(data.frame(
#'       rule = rep("no_capitals", length(bad)),
#'       status = rep("FAIL", length(bad)),
#'       path = bad,
#'       detail = paste0(bad, ": a capital letter in the name", recycle0 = TRUE)
#'     ))
#'   },
#'   pass_detail = "no capital letter in a name",
#'   fix = "rename it in lower case"
#' )
#' checkit::folder_findings(
#'   home,
#'   config = "demo.yml",
#'   rules = list(no_capitals = no_capitals),
#'   sets = file.path(home, "rules"),
#'   scope = function(path, ignore) {
#'     return(list(entries = setdiff(list.files(path), ignore)))
#'   },
#'   set_pattern = "^demo_([0-9]{4})_([0-9]{2})_([0-9]{2})$"
#' )
#' unlink(home, recursive = TRUE)
#' @family runner
#' @export
folder_findings <- function(
  path = ".",
  config = "checkit.yml",
  rules = general_rules(),
  sets = system.file("rules", package = "checkit"),
  scope = default_scope,
  messages = checkit_messages(),
  set_pattern = "^checkit_([0-9]{4})_([0-9]{2})_([0-9]{2})$",
  reserved_ignore = function(set) character(0),
  reserved_rules = character(0)
) {
  cx <- run_context(
    config,
    rules,
    sets,
    scope,
    messages,
    set_pattern,
    reserved_ignore,
    reserved_rules
  )
  return(run_rules(path, cx)$findings)
}

#' The lines that check_folder() prints
#'
#' `folder_report()` gives the lines of [check_folder()]: the line of the
#' rules, one line for each finding and the count line.
#'
#' @inheritParams folder_findings
#' @return A character vector of the lines. The attribute `findings` holds
#'   the findings of [folder_findings()]. The attribute `counts` is a named
#'   integer vector with 5 elements: the counts of PASS, WARN, FAIL, SKIP and
#'   OFF. The count line holds SKIP, after FAIL, only when the count of SKIP
#'   is more than 0.
#' @family runner
#' @export
folder_report <- function(
  path = ".",
  config = "checkit.yml",
  rules = general_rules(),
  sets = system.file("rules", package = "checkit"),
  scope = default_scope,
  messages = checkit_messages(),
  set_pattern = "^checkit_([0-9]{4})_([0-9]{2})_([0-9]{2})$",
  reserved_ignore = function(set) character(0),
  reserved_rules = character(0)
) {
  cx <- run_context(
    config,
    rules,
    sets,
    scope,
    messages,
    set_pattern,
    reserved_ignore,
    reserved_rules
  )
  run <- run_rules(path, cx)
  findings <- run$findings
  lines <- trimws(
    paste0(findings$status, "  ", findings$rule, "  ", findings$detail),
    which = "right"
  )
  counts <- vapply(
    c("PASS", "WARN", "FAIL", "SKIP", "OFF"),
    function(s) return(sum(findings$status == s)),
    integer(1)
  )
  # The count line holds SKIP only when a finding is a SKIP.
  shown <- counts[names(counts) != "SKIP" | counts > 0]
  out <- c(
    rules_line(run$config, cx$config),
    lines,
    paste0(shown, " ", names(shown), collapse = ", ")
  )
  attr(out, "findings") <- findings
  attr(out, "counts") <- counts
  return(out)
}

#' Check a project folder against its rules
#'
#' `check_folder()` prints the lines of [folder_report()]. In a session that
#' is not interactive, it quits R with status 1 after a FAIL, so a script
#' that calls it fails. A WARN or a SKIP does not quit R.
#'
#' @inheritParams folder_findings
#' @return Invisibly, the findings of [folder_findings()].
#' @family runner
#' @export
check_folder <- function(
  path = ".",
  config = "checkit.yml",
  rules = general_rules(),
  sets = system.file("rules", package = "checkit"),
  scope = default_scope,
  messages = checkit_messages(),
  set_pattern = "^checkit_([0-9]{4})_([0-9]{2})_([0-9]{2})$",
  reserved_ignore = function(set) character(0),
  reserved_rules = character(0)
) {
  lines <- folder_report(
    path,
    config,
    rules,
    sets,
    scope,
    messages,
    set_pattern,
    reserved_ignore,
    reserved_rules
  )
  cat(lines, sep = "\n")
  if (!interactive() && attr(lines, "counts")[["FAIL"]] > 0) {
    quit_r(1)
  }
  return(invisible(attr(lines, "findings")))
}

# Quits R with the status `status`. In one place, so that the tests can mock
# it.
quit_r <- function(status) {
  quit(save = "no", status = status)
  return(invisible(NULL))
}

# The arguments of folder_findings() after their checks, as one list.
run_context <- function(
  config,
  rules,
  sets,
  scope,
  messages,
  set_pattern,
  reserved_ignore,
  reserved_rules
) {
  check_registry(rules)
  if (!is_one_string(config) || !is_one_string(set_pattern)) {
    stop("config and set_pattern MUST each be one string.", call. = FALSE)
  }
  if (!is.function(scope) || !is.function(reserved_ignore)) {
    stop("scope and reserved_ignore MUST each be a function.", call. = FALSE)
  }
  texts <- c("program", "version", "check_function", "help", "starter_line")
  if (!is.list(messages) || !all(texts %in% names(messages))) {
    stop(
      "messages MUST be a list with the names ",
      paste(texts, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  named <- is.character(reserved_rules) && !is.null(names(reserved_rules))
  if (length(reserved_rules) > 0 && !named) {
    stop("reserved_rules MUST be a named character vector.", call. = FALSE)
  }
  return(list(
    config = config,
    rules = rules,
    sets = sets,
    scope = scope,
    messages = messages,
    set_pattern = set_pattern,
    reserved_ignore = reserved_ignore,
    reserved_rules = reserved_rules
  ))
}

# The config of the project `path` and the findings of every rule, at the
# level of the config and after the key allow. Returns a list with `config`
# and `findings`.
run_rules <- function(path, cx) {
  if (!dir.exists(path)) {
    stop("The project folder does not exist: ", path, call. = FALSE)
  }
  config <- read_config(path, cx)
  files <- scope_cache(path, config$ignore, cx$scope)
  packages <- set_packages(config$set, cx)
  out <- list()
  # A rule that the set of the project does not have does not run, and
  # prints no line. The key packages of the set is not a rule.
  run <- setdiff(intersect(names(cx$rules), names(config$rules)), "packages")
  for (name in run) {
    entry <- config$rules[[name]]
    out[[name]] <- rule_findings(
      path,
      name,
      cx$rules[[name]],
      entry,
      list(set = config$set, packages = packages),
      files(isTRUE(entry$locked)),
      cx$config
    )
  }
  findings <- apply_allow(bind_findings(out), config, cx$config)
  return(list(
    config = config,
    findings = add_fix(findings, cx$rules, cx$config)
  ))
}

# A function of `locked` that gives the files of the scope: with the folders
# of `ignore` left out for a rule that is not locked, and with every folder
# for a locked rule. Each scope runs once, when a rule first needs it.
scope_cache <- function(path, ignore, scope) {
  cache <- new.env(parent = emptyenv())
  return(function(locked) {
    key <- if (locked) "locked" else "open"
    if (is.null(cache[[key]])) {
      cache[[key]] <- scope(path, if (locked) character(0) else ignore)
    }
    return(cache[[key]])
  })
}

# Findings in the shape of a rule: one row for each element of `path`.
finding_rows <- function(rule, status, path, detail) {
  return(data.frame(
    rule = rep(rule, length(path)),
    status = rep(status, length(path)),
    path = path,
    detail = detail
  ))
}

# The rows of the list of findings `rows`, as one data.frame.
bind_findings <- function(rows) {
  if (length(rows) == 0) {
    return(finding_rows(
      character(0),
      character(0),
      character(0),
      character(0)
    ))
  }
  return(do.call(rbind, unname(rows)))
}

# The key packages of the rule set `set` of the folder `cx$sets`, a named
# list, or an empty list when the set has no such key. A number and a
# boolean word stay the text of the file, so the version 1.0 stays "1.0"
# and not 1, and the name y stays "y".
set_packages <- function(set, cx) {
  text <- readLines(
    file.path(cx$sets, paste0(set, ".yml")),
    warn = FALSE,
    encoding = "UTF-8"
  )
  as_text <- function(x) return(x)
  x <- yaml::yaml.load(
    paste(text, collapse = "\n"),
    handlers = list(
      "float#fix" = as_text,
      int = as_text,
      "bool#yes" = as_text,
      "bool#no" = as_text
    )
  )
  packages <- x[["packages"]]
  if (is.null(packages)) {
    return(list())
  }
  return(packages)
}

# The findings of the rule `name`, with the rule() `def` and the entry
# `entry` of the config. A rule that is off gives one OFF row. Each finding
# of a rule that runs, other than a PASS or a SKIP, gets the level of the
# rule as its status. `set` is a
# list with `set`, the name of the set of the project, and `packages`, its
# key packages. A rule function with the argument `set` gets the name, and
# one with the argument `packages` gets the key.
rule_findings <- function(path, name, def, entry, set, files, config) {
  if (identical(entry$level, "off")) {
    return(finding_rows(name, "OFF", "", paste("off in", config)))
  }
  args <- c(
    list(path, files),
    entry[setdiff(names(entry), c("level", "locked"))]
  )
  if ("set" %in% names(formals(def$fn))) {
    args$set <- set$set
  }
  if ("packages" %in% names(formals(def$fn))) {
    args["packages"] <- list(set$packages)
  }
  found <- do.call(def$fn, args)
  if (nrow(found) == 0) {
    pass <- if (is.function(def$pass_detail)) {
      def$pass_detail(entry)
    } else {
      def$pass_detail
    }
    return(finding_rows(name, "PASS", "", pass))
  }
  # A SKIP keeps its status at each level.
  open <- !found$status %in% c("PASS", "SKIP")
  found$status[open] <- toupper(entry$level)
  return(found)
}

# The findings after the key allow. An allowed finding is a WARN with
# "(allowed)" at the end. An entry does not change a PASS, an OFF or a
# SKIP. An entry that matches no other finding is a WARN of the rule allow.
apply_allow <- function(findings, rules, config) {
  allow <- rules$allow
  if (nrow(allow) == 0) {
    return(findings)
  }
  open <- !findings$status %in% c("PASS", "OFF", "SKIP")
  # covers[i, j]: the entry j covers the finding i, because the finding has
  # the path of the entry or a path under it.
  covers <- vapply(
    seq_len(nrow(allow)),
    function(j) {
      return(
        open &
          findings$rule == allow$rule[j] &
          (findings$path == allow$path[j] |
            startsWith(findings$path, paste0(allow$path[j], "/")))
      )
    },
    logical(nrow(findings))
  )
  covers <- matrix(covers, nrow = nrow(findings), ncol = nrow(allow))
  allowed <- rowSums(covers) > 0
  findings$status[allowed] <- "WARN"
  findings$detail[allowed] <- paste(findings$detail[allowed], "(allowed)")
  stale <- allow[colSums(covers) == 0, , drop = FALSE]
  off <- vapply(
    stale$rule,
    function(r) return(identical(rules$rules[[r]]$level, "off")),
    logical(1)
  )
  return(rbind(
    findings,
    finding_rows(
      "allow",
      "WARN",
      rep(config, nrow(stale)),
      paste0(
        config,
        ": the entry allow: ",
        stale$rule,
        ": ",
        stale$written,
        " matches no finding",
        ifelse(off, ", because the rule is off", ""),
        recycle0 = TRUE
      )
    )
  ))
}

# The fix of a finding on a file that R cannot parse, for each rule.
parse_fix <- "correct the syntax of the file"

# The findings with the fix of their rule at the end of the detail of each
# WARN and FAIL, as "<detail>. Fix: <fix>.". The fix of a rule of the
# registry `registry` is a string or a function of the detail. The rule
# allow has the fix "remove the entry from <config>". A file that R cannot
# parse gets the fix parse_fix, whatever its rule.
add_fix <- function(findings, registry, config) {
  open <- findings$status %in% c("WARN", "FAIL")
  detail <- sub("(?<!\\.)\\.$", "", findings$detail[open], perl = TRUE)
  rules <- findings$rule[open]
  fixes <- c(
    lapply(registry, function(r) return(r$fix)),
    list(allow = paste("remove the entry from", config))
  )
  fix <- vapply(
    seq_along(detail),
    function(i) {
      f <- fixes[[rules[i]]]
      if (is.function(f)) {
        return(f(detail[i]))
      }
      if (is.null(f)) {
        return(NA_character_)
      }
      return(f)
    },
    character(1)
  )
  fix[grepl(": R cannot parse it( \\(allowed\\))?$", detail)] <- parse_fix
  findings$detail[open] <- paste0(detail, ". Fix: ", fix, ".", recycle0 = TRUE)
  return(findings)
}

# The first line of check_folder(): the set, and the counts of the
# overrides, the allowed paths and the ignored folders of the config file
# `config`.
rules_line <- function(rules, config) {
  n_over <- length(rules$overrides)
  n_allow <- nrow(rules$allow)
  return(paste0(
    "Rules: ",
    rules$set,
    ", ",
    n_over,
    if (n_over == 1) " override, " else " overrides, ",
    n_allow,
    if (n_allow == 1) " allowed path" else " allowed paths",
    if (length(rules$ignore) == 1) ", 1 ignored folder",
    if (length(rules$ignore) > 1) {
      paste0(", ", length(rules$ignore), " ignored folders")
    },
    " (",
    config,
    ")"
  ))
}
