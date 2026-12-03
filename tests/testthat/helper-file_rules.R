# Test projects for the tests of the rules rule_set_pinned,
# lower_case_names, frozen_versions_unchanged, changelog_with_code and
# gitexclude_not_tracked. Each project has a checkit.yml of the test set
# checkit_2026_01_01, in a folder of sets outside the project.

file_set <- c(
  "packages: {stats: 0.0.1}",
  "rule_set_pinned: fail",
  "lower_case_names: fail",
  "frozen_versions_unchanged: fail",
  "changelog_with_code: warn",
  "gitexclude_not_tracked:",
  "  level: fail",
  "  locked: true"
)

# A project with R/ok.R and README.md that passes each rule of file_set, and
# the set `set`. Returns a list with `home` and `sets`.
file_project <- function(set = file_set, env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  sets <- withr::local_tempdir(.local_envir = env)
  writeLines(set, file.path(sets, "checkit_2026_01_01.yml"))
  writeLines("extends: checkit_2026_01_01", file.path(home, "checkit.yml"))
  dir.create(file.path(home, "R"))
  writeLines("x <- 1", file.path(home, "R", "ok.R"))
  writeLines("# A fake project", file.path(home, "README.md"))
  return(list(home = home, sets = sets))
}

# The findings of the general rules, or of `rules`, for the project `p`,
# with the scope `scope`.
file_findings <- function(p, scope = default_scope, rules = general_rules()) {
  return(folder_findings(p$home, rules = rules, sets = p$sets, scope = scope))
}

# The set file_set with the key packages `packages`, one line of YAML.
set_with_packages <- function(packages) {
  return(c(paste0("packages: ", packages), file_set[-1]))
}

# Runs git with the arguments `args` in the folder `home`, with a fake user,
# and stops when git fails.
run_git <- function(home, ...) {
  out <- system2(
    Sys.which("git"),
    c(
      "-C",
      shQuote(home),
      "-c",
      "user.name=Test",
      "-c",
      "user.email=test@example.com",
      "-c",
      "commit.gpgsign=false",
      ...
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  if (!is.null(attr(out, "status"))) {
    stop("git failed: ", paste(out, collapse = "\n"))
  }
  return(invisible(out))
}

# The project `home` as a git repository with one commit of each file.
git_commit_all <- function(home) {
  run_git(home, "init", "-q")
  run_git(home, "add", "-A")
  run_git(home, "commit", "-q", "-m", "start")
  return(invisible(home))
}
