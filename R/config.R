# The config reader: the config file in the top folder of a project, and the
# dated rule sets in the folder `sets` that it extends. `cx` is the list
# that run_context() gives: the arguments of folder_findings() after their
# checks.

# The top-level keys of the config file.
config_keys <- c("extends", "rules", "allow", "ignore")

# The levels of a rule.
rule_levels <- c("fail", "warn", "off")

#' The texts of the config messages of checkit
#'
#' `checkit_messages()` gives the default `messages` argument of
#' [folder_findings()]. A package that runs its own rules passes its own list
#' with the same names.
#'
#' @return A named list of five strings:
#'   - `program`: the name in the error about an unknown rule set.
#'   - `version`: the version in that error.
#'   - `check_function`: the function in the error about an unknown rule and
#'     in the error about a missing config file.
#'   - `help`: the help topic in the error about a missing config file.
#'   - `starter_line`: the one line of a new config file.
#' @examples
#' checkit::checkit_messages()$check_function
#' @family runner
#' @export
checkit_messages <- function() {
  sets <- set_names(
    system.file("rules", package = "checkit"),
    default_set_pattern
  )
  return(list(
    program = "checkit",
    version = as.character(utils::packageVersion("checkit")),
    check_function = "check_folder()",
    help = "?check_folder",
    starter_line = paste0("extends: ", utils::tail(sets, 1))
  ))
}

# The pattern of the name of a rule set of checkit.
default_set_pattern <- "^checkit_([0-9]{4})_([0-9]{2})_([0-9]{2})$"

# The names of the rule sets in the folder `sets`, oldest first: each file
# <name>.yml whose <name> matches `set_pattern`.
set_names <- function(sets, set_pattern) {
  files <- list.files(sets, pattern = "\\.yml$")
  names <- sub("\\.yml$", "", files)
  return(sort(names[grepl(set_pattern, names)], method = "radix"))
}

# The date of the rule set `set`, as a Date. The three groups of
# `set_pattern` are the year, the month and the day.
set_date <- function(set, set_pattern) {
  return(as.Date(sub(set_pattern, "\\1-\\2-\\3", set), format = "%Y-%m-%d"))
}

# TRUE when the set `set` is the set `first` or newer.
set_is_from <- function(set, first, set_pattern) {
  return(set_date(set, set_pattern) >= set_date(first, set_pattern))
}

# Reads a YAML file. A word that YAML reads as a boolean, such as off, yes,
# no, on, y, true and false, stays its text with the class
# checkit_yaml_bool. So the level off is "off" and not FALSE. A sequence
# stays a list, so that each element keeps its class.
read_yaml_file <- function(file) {
  bool <- function(x) return(structure(x, class = "checkit_yaml_bool"))
  text <- readLines(file, warn = FALSE, encoding = "UTF-8")
  return(yaml::yaml.load(
    paste(text, collapse = "\n"),
    handlers = list(
      "bool#yes" = bool,
      "bool#no" = bool,
      seq = function(x) return(x)
    )
  ))
}

# TRUE when YAML read `x` as a boolean word.
is_yaml_bool <- function(x) {
  return(inherits(x, "checkit_yaml_bool"))
}

# A value of the config file as text for a message: null for a missing value.
show_value <- function(x) {
  if (is.null(x)) {
    return("null")
  }
  return(paste(format(unlist(x)), collapse = " "))
}

# The rule set `name` of the folder `cx$sets`: one entry for each rule. Each
# entry is a list with `level`, `locked` and the parameters of the rule. A
# parameter that is a list of single values becomes a vector.
read_set <- function(name, cx) {
  x <- read_yaml_file(file.path(cx$sets, paste0(name, ".yml")))
  return(lapply(x, function(entry) {
    if (!is.list(entry)) {
      entry <- list(level = entry)
    }
    # YAML reads off as a boolean word. The class of the word goes here, so
    # the level off in a set turns the rule off.
    entry$level <- as.vector(entry$level)
    entry$locked <- identical(as.vector(entry$locked), "true")
    for (param in setdiff(names(entry), c("level", "locked"))) {
      entry[[param]] <- flat_param(entry[[param]])
    }
    return(entry)
  }))
}

# `value` as a vector when it is an unnamed list of single values, and
# `value` itself otherwise.
flat_param <- function(value) {
  single <- is.list(value) &&
    is.null(names(value)) &&
    all(vapply(
      value,
      function(v) return(is.atomic(v) && length(v) == 1),
      logical(1)
    ))
  if (!single || length(value) == 0) {
    return(value)
  }
  return(as.vector(unlist(value)))
}

# The rules of the project in the folder `home`: the set that the config
# file extends, with the changes and the exceptions of the config file.
# Returns a list with `set`, `rules` (one merged entry for each rule),
# `overrides` (the names of the rules that the config file changes), `allow`
# (a data.frame with the columns `rule`, `path` and `written`) and `ignore`.
read_config <- function(home, cx) {
  config <- cx$config
  file <- file.path(home, config)
  if (!file.exists(file)) {
    stop(
      "There is no ",
      config,
      " in ",
      home,
      ". Create it with this one line:\n\n",
      cx$messages$starter_line,
      "\n\nThe line names the house rules of ",
      cx$messages$check_function,
      ". ",
      cx$messages$help,
      " tells how ",
      config,
      " changes them.",
      call. = FALSE
    )
  }
  x <- tryCatch(read_yaml_file(file), error = function(e) {
    stop(
      config,
      " is not valid YAML. The yaml package says: ",
      trimws(conditionMessage(e), which = "right"),
      call. = FALSE
    )
  })
  out <- parse_config(x, cx)
  files <- out$ignore[
    file.exists(file.path(home, out$ignore)) &
      !dir.exists(file.path(home, out$ignore))
  ]
  if (length(files) > 0) {
    stop(
      config,
      ": the entry ignore: ",
      files[1],
      " is not a folder. ignore names folders only.",
      call. = FALSE
    )
  }
  return(out)
}

# The rules of the parsed config file `x`, as read_config() returns them.
parse_config <- function(x, cx) {
  if (is.null(x)) {
    x <- list()
  }
  if (!is.list(x) || (length(x) > 0 && is.null(names(x)))) {
    stop(
      cx$config,
      " MUST be a map with the keys extends, rules, allow and ignore.",
      call. = FALSE
    )
  }
  unknown <- setdiff(names(x), config_keys)
  if (length(unknown) > 0) {
    stop(
      cx$config,
      ": the key ",
      unknown[1],
      " is not known. The keys are extends, rules, allow and ignore.",
      call. = FALSE
    )
  }
  set <- check_extends(x[["extends"]], cx)
  rules <- read_set(set, cx)
  overrides <- check_map(x[["rules"]], "rules", set, rules, cx)
  for (rule in names(overrides)) {
    rules[[rule]] <- merge_override(rule, overrides[[rule]], rules[[rule]], cx)
  }
  allow <- parse_allow(
    check_map(x[["allow"]], "allow", set, rules, cx),
    rules,
    cx
  )
  return(list(
    set = set,
    rules = rules,
    overrides = names(overrides),
    allow = allow,
    ignore = parse_ignore(x[["ignore"]], set, cx)
  ))
}

# The name of the set of the key extends, after the checks.
check_extends <- function(extends, cx) {
  if (is.null(extends)) {
    stop(
      cx$config,
      " has no key extends. Add this line:\n\n",
      cx$messages$starter_line,
      call. = FALSE
    )
  }
  sets <- set_names(cx$sets, cx$set_pattern)
  if (!is_one_string(extends) || !extends %in% sets) {
    stop(
      cx$config,
      ": extends: ",
      show_value(extends),
      " is not a rule set of ",
      cx$messages$program,
      " ",
      cx$messages$version,
      ". The sets are: ",
      paste(sets, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  return(extends)
}

# The value of the key `key`, a map of rule names. NULL gives an empty map.
# Stops on an unknown rule name, with the nearest known name, and on a rule
# that the set `set`, with the rules `rules`, does not have.
check_map <- function(x, key, set, rules, cx) {
  if (is.null(x)) {
    return(list())
  }
  if (!is.list(x) || is.null(names(x)) || any(!nzchar(names(x)))) {
    stop(
      cx$config,
      ": ",
      key,
      ": MUST be a map from the names of rules, for example ",
      key,
      ":\n  lower_case_names: ...",
      call. = FALSE
    )
  }
  for (rule in names(x)) {
    check_rule_name(rule, key, cx)
    check_rule_in_set(rule, key, set, rules, cx)
  }
  return(x)
}

# Stops when the rule `rule` is not in the set `set`, with the rules
# `rules`. The error names the oldest set that has it.
check_rule_in_set <- function(rule, key, set, rules, cx) {
  if (rule %in% names(rules)) {
    return(invisible(rule))
  }
  sets <- set_names(cx$sets, cx$set_pattern)
  has <- sets[vapply(
    sets,
    function(s) return(rule %in% names(read_set(s, cx))),
    logical(1)
  )]
  stop(
    cx$config,
    ": ",
    key,
    ": ",
    rule,
    " is not a rule of the set ",
    set,
    ". The oldest set with it is ",
    has[1],
    ". To use it, change extends: to that set or a newer one.",
    call. = FALSE
  )
}

# Stops when `rule` is a name of `cx$reserved_rules`, or is not a rule of
# the registry `cx$rules`.
check_rule_name <- function(rule, key, cx) {
  if (rule %in% names(cx$reserved_rules)) {
    stop(
      cx$config,
      ": ",
      key,
      ": ",
      rule,
      " ",
      cx$reserved_rules[[rule]],
      call. = FALSE
    )
  }
  known <- names(cx$rules)
  if (!rule %in% known) {
    # A name that is part of a rule name, as cyclomatic, comes first.
    nearest <- known[order(
      utils::adist(rule, known, partial = TRUE),
      utils::adist(rule, known)
    )[1]]
    stop(
      cx$config,
      ": ",
      key,
      ": ",
      rule,
      " is not a rule of ",
      cx$messages$check_function,
      ". The nearest rule is ",
      nearest,
      ".",
      call. = FALSE
    )
  }
  return(invisible(rule))
}

# The sentence of a locked rule `rule` at the end of an error: a space and
# the locked_reason of the rule, or nothing.
locked_tail <- function(rule, cx) {
  reason <- cx$rules[[rule]]$locked_reason
  if (is.null(reason)) {
    return("")
  }
  return(paste0(" ", reason))
}

# The entry of `rule` in the set, `entry`, with the override `value` of the
# config file, after the checks. apply_override() sets the parameters.
merge_override <- function(rule, value, entry, cx) {
  where <- paste0(cx$config, ": rules: ", rule)
  if (is_one_string(value)) {
    value <- list(level = value)
  }
  if (!is.list(value) || is.null(names(value))) {
    stop(
      where,
      " MUST be a level, fail, warn or off, or a map such as ",
      "{level: warn}.",
      call. = FALSE
    )
  }
  check_override_keys(value, entry, where, cx)
  for (name in names(value)) {
    value[name] <- list(check_param(name, value[[name]], where, rule, cx))
  }
  if (
    isTRUE(entry$locked) &&
      !is.null(value$level) &&
      value$level != entry$level
  ) {
    stop(
      where,
      " is locked, so ",
      cx$config,
      " cannot set it to ",
      value$level,
      ".",
      locked_tail(rule, cx),
      call. = FALSE
    )
  }
  return(apply_override(entry, value))
}

# The entry `entry` of the set with each parameter of the override `value`.
# A parameter that the config file sets as a sequence or a scalar replaces
# the value of the set whole. A parameter that it sets as a map merges key by
# key, and a null drops the parameter, as utils::modifyList() does.
apply_override <- function(entry, value) {
  for (name in names(value)) {
    param <- value[[name]]
    if (is.null(param) || (is.list(param) && !is.null(names(param)))) {
      entry <- utils::modifyList(entry, value[name])
    } else {
      entry[name] <- list(param)
    }
  }
  return(entry)
}

# Stops when the override `value` sets locked, or a parameter that the
# entry `entry` of the set does not have.
check_override_keys <- function(value, entry, where, cx) {
  if ("locked" %in% names(value)) {
    stop(
      where,
      ": locked is a field of the rule set, and ",
      cx$config,
      " cannot set it.",
      call. = FALSE
    )
  }
  params <- setdiff(names(entry), c("level", "locked"))
  unknown <- setdiff(names(value), c("level", params))
  if (length(unknown) > 0) {
    stop(
      where,
      " has no parameter ",
      unknown[1],
      ". ",
      if (length(params) == 0) {
        "It has no parameter."
      } else {
        paste0("Its parameters are: ", paste(params, collapse = ", "), ".")
      },
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The value `value` of the parameter `name` of the rule `rule`, after its
# check. The config reader checks the level. The function check_params of
# the rule checks each other parameter, and a rule without it takes the
# value as it is.
check_param <- function(name, value, where, rule, cx) {
  if (name == "level") {
    if (!is_one_string(value) || !value %in% rule_levels) {
      stop(
        where,
        ": level is ",
        show_value(value),
        ", and it MUST be fail, warn or off.",
        call. = FALSE
      )
    }
    return(as.vector(value))
  }
  check <- cx$rules[[rule]]$check_params
  if (is.null(check)) {
    return(value)
  }
  entry <- list()
  entry[name] <- list(value)
  return(check(entry, rule, cx$config)[[name]])
}
