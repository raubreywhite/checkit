#' Define a rule
#'
#' `rule()` gives one entry of a registry, the named list of rules that
#' [folder_findings()] runs. The name of the entry in the registry is the name
#' of the rule.
#'
#' The runner calls `fn(path, files, ...)`. `path` is the project folder, and
#' `files` is the list that the `scope` argument of [folder_findings()] gives.
#' The parameters of the entry of the rule set, such as `limit`, arrive as
#' named arguments. When `fn` has an argument `set`, `set` is the name of the
#' rule set of the project. `fn` returns a data.frame with the columns `rule`,
#' `status`, `path` and `detail`, one row for each finding. Zero rows means
#' PASS. A row MAY have the status `"SKIP"`. At the levels `fail` and `warn`,
#' the runner keeps it as SKIP, with no fix. The runner gives each other row
#' that is not PASS the level of the rule.
#'
#' @param fn The function of the rule, as described above.
#' @param pass_detail The detail of the PASS line. It is a string, or a
#'   function of the entry of the rule in the rule set. The entry is a list
#'   with `level` and the parameters.
#' @param fix The fix of each WARN and FAIL: a string, or a function of the
#'   detail of the finding that returns a string. The runner adds
#'   `". Fix: <fix>."` to the detail.
#' @param check_params `NULL`, or a function `check_params(entry, name,
#'   config)`. The config reader calls it once for each parameter that the
#'   config file sets, other than `level`. `entry` is a named list with that
#'   one parameter, `name` is the name of the rule and `config` is the name of
#'   the config file. It returns `entry` with the checked value, or it stops
#'   with the config error text.
#' @param locked_reason `NULL`, or one sentence that tells why the rule is
#'   locked. A rule set marks a rule locked with `locked: true`. The config
#'   file cannot change the level of a locked rule or allow a path for it.
#'   The config reader adds this sentence to that error.
#' @return A list of class `checkit_rule` with the elements `fn`,
#'   `pass_detail`, `fix`, `check_params` and `locked_reason`.
#' @examples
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
#' names(no_capitals)
#' @family runner
#' @export
rule <- function(
  fn,
  pass_detail,
  fix,
  check_params = NULL,
  locked_reason = NULL
) {
  if (!is.function(fn)) {
    stop("fn MUST be a function.", call. = FALSE)
  }
  if (!is.function(pass_detail) && !is_one_string(pass_detail)) {
    stop("pass_detail MUST be one string or a function.", call. = FALSE)
  }
  if (!is.function(fix) && !is_one_string(fix)) {
    stop("fix MUST be one string or a function.", call. = FALSE)
  }
  if (!is.null(check_params) && !is.function(check_params)) {
    stop("check_params MUST be NULL or a function.", call. = FALSE)
  }
  if (!is.null(locked_reason) && !is_one_string(locked_reason)) {
    stop("locked_reason MUST be NULL or one string.", call. = FALSE)
  }
  out <- list(
    fn = fn,
    pass_detail = pass_detail,
    fix = fix,
    check_params = check_params,
    locked_reason = locked_reason
  )
  return(structure(out, class = "checkit_rule"))
}

#' Compose registries of rules
#'
#' `compose_rules()` joins registries, each a named list of [rule()] entries.
#' An entry of a later registry replaces the entry of the same name of an
#' earlier registry.
#'
#' The result holds each name once, in the order in which the names first
#' appear. Use `compose_rules()`, not `c()`: `c()` keeps both entries of a
#' name, and `[[` then returns the first.
#'
#' @param ... Registries: named lists of [rule()] entries.
#' @return A named list of [rule()] entries.
#' @examples
#' pass <- function(path, files) {
#'   return(data.frame(
#'     rule = character(0),
#'     status = character(0),
#'     path = character(0),
#'     detail = character(0)
#'   ))
#' }
#' old <- checkit::rule(pass, "the old text", "fix it")
#' new <- checkit::rule(pass, "the new text", "fix it")
#' both <- checkit::compose_rules(list(a = old), list(a = new))
#' both[["a"]]$pass_detail
#' @family runner
#' @export
compose_rules <- function(...) {
  out <- list()
  for (registry in list(...)) {
    check_registry(registry)
    for (name in names(registry)) {
      out[[name]] <- registry[[name]]
    }
  }
  return(out)
}

# Stops when `registry` is not a named list of rule() entries, each name
# once.
check_registry <- function(registry) {
  ok <- is.list(registry) &&
    (length(registry) == 0 ||
      (!is.null(names(registry)) &&
        all(nzchar(names(registry))) &&
        anyDuplicated(names(registry)) == 0))
  if (!ok) {
    stop(
      "A registry MUST be a list of rules with one name for each rule.",
      call. = FALSE
    )
  }
  is_rule <- vapply(
    registry,
    function(r) return(inherits(r, "checkit_rule")),
    logical(1)
  )
  if (!all(is_rule)) {
    stop(
      "The entry ",
      names(registry)[!is_rule][1],
      " of the registry is not a rule. Make it with checkit::rule().",
      call. = FALSE
    )
  }
  return(invisible(registry))
}

# TRUE when `x` is one string that is not NA.
is_one_string <- function(x) {
  return(is.character(x) && length(x) == 1 && !is.na(x))
}

# One whole number of 1 or more, and not Inf.
is_count <- function(x) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x)) {
    return(FALSE)
  }
  return(is.finite(x) && x >= 1 && x == round(x))
}
