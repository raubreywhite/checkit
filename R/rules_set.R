# The rule rule_set_pinned: the packages that the rule set of the project
# names are installed, each at its minimum version or newer.

# The rule rule_set_pinned. `packages` is the key packages of the set `set`,
# a map from the name of a package to its minimum version, as the runner
# gives it. A FAIL for each package, in the order of `packages`, that is not
# installed or is older than its minimum. The path of each finding is "".
rule_rule_set_pinned <- function(path, files, set, packages) {
  rule <- "rule_set_pinned"
  if (length(packages) == 0) {
    return(finding_rows(rule, "FAIL", character(0), character(0)))
  }
  minimum <- unlist(packages)
  ok <- !is.null(names(packages)) &&
    all(nzchar(names(packages))) &&
    length(minimum) == length(packages) &&
    !anyNA(package_version(as.character(minimum), strict = FALSE))
  if (!ok) {
    stop(
      "The key packages of the rule set ",
      set,
      " MUST map the name of each package to one version, such as ",
      "checkit: 2026.12.3.",
      call. = FALSE
    )
  }
  minimum <- as.character(minimum)
  detail <- vapply(
    seq_along(minimum),
    function(i) {
      return(pinned_detail(names(packages)[i], minimum[i], set))
    },
    character(1)
  )
  detail <- detail[!is.na(detail)]
  return(finding_rows(rule, "FAIL", rep("", length(detail)), detail))
}

# The detail of the FAIL of the package `pkg`, which the set `set` needs at
# the version `minimum` or newer, or NA when the installed version is
# `minimum` or newer.
pinned_detail <- function(pkg, minimum, set) {
  if (length(find.package(pkg, quiet = TRUE)) == 0) {
    return(paste0(
      pkg,
      ": not installed, and the rule set ",
      set,
      " needs ",
      pkg,
      " ",
      minimum,
      " or newer"
    ))
  }
  installed <- utils::packageVersion(pkg)
  if (installed >= package_version(minimum)) {
    return(NA_character_)
  }
  return(paste0(
    pkg,
    ": version ",
    installed,
    " is installed, and the rule set ",
    set,
    " needs ",
    minimum,
    " or newer"
  ))
}
