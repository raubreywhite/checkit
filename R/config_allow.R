# The keys allow and ignore of the config file, and the checks of the
# parameters that a rule MAY use in its check_params.

# The exceptions of the key allow, as a data.frame with the columns `rule`,
# `path` (the path that a finding MUST have) and `written` (the path as the
# config file writes it). A final / of a folder is dropped from `path`,
# because a finding gives a folder without it.
parse_allow <- function(allow, rules, cx) {
  out <- list()
  for (rule in names(allow)) {
    if (isTRUE(rules[[rule]]$locked)) {
      stop(
        cx$config,
        ": allow: ",
        rule,
        " is locked, so ",
        cx$config,
        " cannot allow a path for it.",
        locked_tail(rule, cx),
        call. = FALSE
      )
    }
    paths <- allow_paths(rule, allow[[rule]], cx)
    check_allow_paths(rule, paths, cx)
    out[[rule]] <- data.frame(
      rule = rep(rule, length(paths)),
      path = sub("/$", "", as.character(paths)),
      written = as.character(paths)
    )
  }
  if (length(out) == 0) {
    return(data.frame(
      rule = character(0),
      path = character(0),
      written = character(0)
    ))
  }
  return(do.call(rbind, unname(out)))
}

# The paths of the rule `rule` under allow, as a character vector. Stops
# when `value` is not a list of strings that are not empty.
allow_paths <- function(rule, value, cx) {
  if (is_one_string(value)) {
    value <- list(value)
  }
  ok <- is.list(value) &&
    is.null(names(value)) &&
    all(vapply(
      value,
      function(v) return(is_one_string(v) && nzchar(v) && !is_yaml_bool(v)),
      logical(1)
    ))
  if (!ok) {
    stop(
      cx$config,
      ": allow: ",
      rule,
      " MUST be a path or a list of paths, for example [adhoc/notes.R]. ",
      "A path that YAML reads as a word such as off, yes or no needs ",
      "quotes. To turn the rule off, write ",
      rule,
      ": off under rules:.",
      call. = FALSE
    )
  }
  return(as.character(unlist(value)))
}

# Stops on an entry of `paths` under allow: `rule` that is no path inside
# the project: empty after its final /, ".", a path that starts with / or
# ./, or a path with a part "." or "..". Such an entry would cover each
# finding of the rule, or none.
check_allow_paths <- function(rule, paths, cx) {
  path <- sub("/+$", "", paths)
  parts <- strsplit(path, "/", fixed = TRUE)
  bad <- !nzchar(path) |
    startsWith(paths, "/") |
    vapply(
      parts,
      function(p) return(any(p %in% c(".", "..", ""))),
      logical(1)
    )
  if (any(bad)) {
    stop(
      cx$config,
      ": allow: ",
      rule,
      ": ",
      encodeString(paths[bad][1], quote = "\""),
      " is not a path inside the project. Write a path relative to the ",
      "project folder, for example adhoc or adhoc/notes.R. An entry covers ",
      "its path and each path under it.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The folders of the key ignore, without a final /, after the checks. Each
# is one folder at the top level, once, that no regular expression of
# `cx$reserved_ignore(set)` matches. A folder that does not exist is no
# error.
parse_ignore <- function(x, set, cx) {
  if (is.null(x)) {
    return(character(0))
  }
  if (!is.list(x) || !is.null(names(x))) {
    stop(
      cx$config,
      ": ignore MUST be a list of folders, for example ignore: [archive/].",
      call. = FALSE
    )
  }
  one <- vapply(
    x,
    function(e) return(is.character(e) && length(e) == 1),
    logical(1)
  )
  if (!all(one)) {
    stop(
      cx$config,
      ": each entry of ignore MUST be one folder name.",
      call. = FALSE
    )
  }
  out <- sub("/$", "", trimws(unlist(x)))
  bad <- out[!grepl("^[^/]+$", out) | out %in% c(".", "..")]
  if (length(bad) > 0) {
    stop(
      cx$config,
      ": the entry ignore: ",
      bad[1],
      " MUST name one folder at the top level, such as archive/.",
      call. = FALSE
    )
  }
  reserved <- cx$reserved_ignore(set)
  layout <- out[vapply(
    out,
    function(e) {
      return(any(vapply(reserved, grepl, logical(1), x = e)))
    },
    logical(1)
  )]
  if (length(layout) > 0) {
    stop(
      cx$config,
      ": the entry ignore: ",
      layout[1],
      " is a name of the house layout, which the rules exist to check.",
      call. = FALSE
    )
  }
  if (anyDuplicated(out) > 0) {
    stop(
      cx$config,
      ": the entry ignore: ",
      out[anyDuplicated(out)],
      " is there twice.",
      call. = FALSE
    )
  }
  return(out)
}

# The checks that the check_params of a rule MAY call. `where` is the start
# of the message, "<config>: rules: <rule>".

# The value of a limit that is a count, after its check.
check_count_param <- function(value, where) {
  if (!is_count(value)) {
    stop(
      where,
      ": limit is ",
      show_value(value),
      ", and it MUST be a whole number of 1 or more.",
      call. = FALSE
    )
  }
  return(as.integer(value))
}

# The value of a limit that is a share from 0 to 1, after its check.
check_share_param <- function(value, where) {
  ok <- is.numeric(value) &&
    length(value) == 1 &&
    !is.na(value) &&
    value >= 0 &&
    value <= 1
  if (!ok) {
    stop(
      where,
      ": limit is ",
      show_value(value),
      ", and it MUST be a number from 0 to 1, such as 0.25.",
      call. = FALSE
    )
  }
  return(as.numeric(value))
}

# The value of the parameter forbid, a list of the constructs of `known`,
# after its check.
check_forbid_param <- function(value, where, known) {
  if (length(value) == 0) {
    stop(
      where,
      ": forbid is empty. To turn the rule off, set its level to off.",
      call. = FALSE
    )
  }
  if (!is.list(value)) {
    value <- list(value)
  }
  text <- vapply(
    value,
    function(v) return(is_one_string(v) && !is_yaml_bool(v)),
    logical(1)
  )
  value <- unlist(value)
  if (!all(text)) {
    stop(
      where,
      ": forbid MUST be a list of constructs. They are: ",
      paste(known, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  bad <- setdiff(value, known)
  if (length(bad) > 0) {
    stop(
      where,
      ": forbid holds ",
      bad[1],
      ", which is not a construct of the rule. The constructs are: ",
      paste(known, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  return(unique(value))
}
