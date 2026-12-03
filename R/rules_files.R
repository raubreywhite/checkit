# The rules that read the names of the files and git: lower_case_names,
# gitexclude_not_tracked and changelog_with_code.

# The rule lower_case_names: a FAIL for each path of files$entries, in that
# order, with a capital letter in its name. The extension of a file does not
# count. The paths of files$exempt_paths pass.
rule_lower_case_names <- function(path, files) {
  rule <- "lower_case_names"
  entries <- files$entries
  name <- basename(entries)
  is_dir <- dir.exists(file.path(path, entries))
  stem <- ifelse(is_dir, name, tools::file_path_sans_ext(name))
  bad <- grepl("[A-Z]", stem) & !entries %in% files$exempt_paths
  return(finding_rows(
    rule,
    "FAIL",
    entries[bad],
    paste0(entries[bad], ": the name has a capital letter", recycle0 = TRUE)
  ))
}

# The rule gitexclude_not_tracked: a FAIL for each path that git tracks with
# gitexclude in its name, in the order of git ls-files. `holds` ends the
# detail: what such a path holds. Without git, or outside a git repository,
# it gives one PASS row that says so.
rule_gitexclude_not_tracked <- function(
  path,
  files,
  holds = "data that git MUST NOT track"
) {
  rule <- "gitexclude_not_tracked"
  git <- git_binary()
  if (!nzchar(git)) {
    return(finding_rows(
      rule,
      "PASS",
      "",
      "git is not installed, so nothing to check"
    ))
  }
  if (!in_git_repository(git, path)) {
    return(finding_rows(
      rule,
      "PASS",
      "",
      "the project is not a git repository, so nothing to check"
    ))
  }
  tracked <- git_lines(
    git,
    c("-c", "core.quotepath=off", "-C", shQuote(path), "ls-files"),
    path
  )
  bad <- tracked[grepl("gitexclude", tracked, fixed = TRUE)]
  return(finding_rows(
    rule,
    "FAIL",
    bad,
    paste0(
      bad,
      ": git tracks it, and a path with gitexclude in its name holds ",
      holds,
      recycle0 = TRUE
    )
  ))
}

# The rule changelog_with_code: in a git repository, each uncommitted change
# to a path that the regular expression files$changelog_code matches needs a
# change to CHANGELOG.md too. A WARN for each such path, sorted. Without git,
# or outside a git repository, it gives one PASS row that says so.
rule_changelog_with_code <- function(path, files) {
  rule <- "changelog_with_code"
  if (!is_one_string(files$changelog_code)) {
    stop(
      "The scope MUST give changelog_code, one regular expression.",
      call. = FALSE
    )
  }
  git <- git_binary()
  if (!nzchar(git)) {
    return(finding_rows(
      rule,
      "PASS",
      "",
      "git is not installed, so nothing to compare"
    ))
  }
  if (!in_git_repository(git, path)) {
    return(finding_rows(
      rule,
      "PASS",
      "",
      "the project is not a git repository, so nothing to compare"
    ))
  }
  changed <- uncommitted_files(git, path)
  code <- changed[grepl(files$changelog_code, changed)]
  if ("CHANGELOG.md" %in% changed) {
    code <- character(0)
  }
  return(finding_rows(
    rule,
    "WARN",
    code,
    paste0(
      code,
      ": changed since the last commit, and CHANGELOG.md did not change",
      recycle0 = TRUE
    )
  ))
}

# The files of the project in `path` that differ from the last commit,
# relative to `path` and sorted: the staged changes, the changes that are not
# staged, and the untracked files that git does not ignore. A deleted file
# counts. In a repository without a commit, every staged file counts.
uncommitted_files <- function(git, path) {
  args <- c("-c", "core.quotepath=off", "-C", shQuote(path))
  diff <- c("--name-only", "--relative", "--no-renames", "--", ".")
  files <- c(
    git_lines(git, c(args, "diff", "--cached", diff), path),
    git_lines(git, c(args, "diff", diff), path),
    git_lines(
      git,
      c(args, "ls-files", "--others", "--exclude-standard", "--", "."),
      path
    )
  )
  return(sort(unique(files), method = "radix"))
}

# The lines of the output of git with the arguments `args`. Stops when git
# ends with a status other than 0.
git_lines <- function(git, args, path) {
  out <- suppressWarnings(system2(git, args, stdout = TRUE, stderr = FALSE))
  if (!is.null(attr(out, "status"))) {
    stop("git ", args[5], " failed in ", path, call. = FALSE)
  }
  return(out)
}
