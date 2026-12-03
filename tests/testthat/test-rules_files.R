test_that("lower_case_names fails a capital letter in a name and passes a project without one", {
  p <- file_project()
  expect_rule_green("lower_case_names", file_findings(p))
  write_lines(p$home, "Data/Notes.txt", "x")
  write_lines(p$home, "R/Plot.R", "x <- 1")
  found <- file_findings(p)
  expect_rule_red("lower_case_names", found)
  bad <- c("Data", "Data/Notes.txt", "R/Plot.R")
  expect_identical(
    rule_lines(found, "lower_case_names"),
    paste0(
      "FAIL ",
      bad,
      " ",
      bad,
      ": the name has a capital letter. Fix: rename it in lower case."
    )
  )
})

test_that("lower_case_names passes each path of files$exempt_paths", {
  rule <- general_rules()$lower_case_names
  home <- withr::local_tempdir()
  write_lines(home, "Notes/Old.txt", "x")
  write_lines(home, "README.md", "x")
  files <- list(entries = c("Notes", "Notes/Old.txt", "README.md", "a.TXT"))
  found <- rule$fn(home, files)
  expect_identical(found$path, c("Notes", "Notes/Old.txt", "README.md"))
  files$exempt_paths <- c("Notes/Old.txt", "README.md")
  expect_identical(rule$fn(home, files)$path, "Notes")
})

test_that("default_scope exempts the standard names at any depth, the folder R and the top-level tool files", {
  p <- file_project()
  for (f in c(
    "CHANGELOG.md",
    "AGENTS.md",
    "CLAUDE.md",
    "LICENSE",
    "DESCRIPTION",
    "docs/README.md",
    ".Rbuildignore",
    "Demo.Rproj"
  )) {
    write_lines(p$home, f, "x")
  }
  write_lines(p$home, "docs/.Hidden", "x")
  write_lines(p$home, "docs/Demo.Rproj", "x")
  found <- file_findings(p)
  expect_identical(
    sort(found$path[found$rule == "lower_case_names"], method = "radix"),
    c("docs/.Hidden", "docs/Demo.Rproj")
  )
})

test_that("lower_case_names passes a minimal R package under default_scope", {
  p <- file_project()
  for (f in c("DESCRIPTION", "NAMESPACE", "NEWS.md")) {
    write_lines(p$home, f, "x")
  }
  found <- file_findings(p)
  expect_rule_green("lower_case_names", found)
  expect_identical(
    rule_lines(found, "lower_case_names"),
    "PASS  no capital letter in a name"
  )
})

test_that("gitexclude_not_tracked fails a tracked gitexclude path and passes an untracked one", {
  skip_if_not(nzchar(Sys.which("git")), "git is not installed")
  p <- file_project()
  write_lines(p$home, ".gitignore", "*gitexclude*")
  write_lines(p$home, "data_gitexclude/raw.csv", "a,b")
  git_commit_all(p$home)
  expect_rule_green("gitexclude_not_tracked", file_findings(p))
  run_git(p$home, "add", "-f", "data_gitexclude/raw.csv")
  found <- file_findings(p)
  expect_rule_red("gitexclude_not_tracked", found)
  expect_identical(
    rule_lines(found, "gitexclude_not_tracked"),
    paste(
      "FAIL data_gitexclude/raw.csv data_gitexclude/raw.csv: git tracks it,",
      "and a path with gitexclude in its name holds data that git MUST NOT",
      "track. Fix: remove the path from git with git rm --cached, and add",
      "the line *gitexclude* to .gitignore."
    )
  )
})

test_that("gitexclude_not_tracked is locked in a set, and texts gives holds and locked_reason", {
  skip_if_not(nzchar(Sys.which("git")), "git is not installed")
  rules <- general_rules(list(
    gitexclude_not_tracked = list(
      holds = "the own data",
      locked_reason = "The own reason."
    )
  ))
  expect_identical(
    rules$gitexclude_not_tracked$locked_reason,
    "The own reason."
  )
  p <- file_project()
  write_lines(p$home, "x_gitexclude.csv", "a")
  git_commit_all(p$home)
  found <- file_findings(p, rules = rules)
  expect_identical(
    found$detail[found$rule == "gitexclude_not_tracked"],
    paste(
      "x_gitexclude.csv: git tracks it, and a path with gitexclude in its",
      "name holds the own data. Fix: remove the path from git with git rm",
      "--cached, and add the line *gitexclude* to .gitignore."
    )
  )
  writeLines(
    c("extends: checkit_2026_01_01", "rules:", "  gitexclude_not_tracked: off"),
    file.path(p$home, "checkit.yml")
  )
  expect_error(
    file_findings(p, rules = rules),
    paste(
      "checkit.yml: rules: gitexclude_not_tracked is locked, so checkit.yml",
      "cannot set it to off. The own reason."
    ),
    fixed = TRUE
  )
})

test_that("gitexclude_not_tracked and changelog_with_code pass outside a git repository", {
  p <- file_project()
  found <- file_findings(p)
  expect_identical(
    rule_lines(found, "gitexclude_not_tracked"),
    "PASS  the project is not a git repository, so nothing to check"
  )
  expect_identical(
    rule_lines(found, "changelog_with_code"),
    "PASS  the project is not a git repository, so nothing to compare"
  )
})

test_that("changelog_with_code warns on changed code without CHANGELOG.md and passes with it", {
  skip_if_not(nzchar(Sys.which("git")), "git is not installed")
  p <- file_project()
  write_lines(p$home, "CHANGELOG.md", "# Changes")
  git_commit_all(p$home)
  expect_rule_green("changelog_with_code", file_findings(p))
  write_lines(p$home, "R/ok.R", "x <- 2")
  write_lines(p$home, "R/new.R", "y <- 1")
  write_lines(p$home, "notes.txt", "not code")
  found <- file_findings(p)
  expect_rule_red("changelog_with_code", found, level = "warn")
  expect_identical(
    rule_lines(found, "changelog_with_code"),
    paste0(
      "WARN ",
      c("R/new.R R/new.R", "R/ok.R R/ok.R"),
      ": changed since the last commit, and CHANGELOG.md did not change. ",
      "Fix: add what changed and why to CHANGELOG.md."
    )
  )
  write_lines(p$home, "CHANGELOG.md", c("# Changes", "- x is 2"))
  expect_rule_green("changelog_with_code", file_findings(p))
})

test_that("changelog_with_code reads the regular expression files$changelog_code", {
  skip_if_not(nzchar(Sys.which("git")), "git is not installed")
  p <- file_project()
  git_commit_all(p$home)
  write_lines(p$home, "notes.txt", "x")
  rule <- general_rules()$changelog_with_code
  expect_identical(
    rule$fn(p$home, list(changelog_code = "^notes"))$path,
    "notes.txt"
  )
  expect_identical(nrow(rule$fn(p$home, list(changelog_code = "^R/"))), 0L)
  expect_error(
    rule$fn(p$home, list()),
    "The scope MUST give changelog_code, one regular expression.",
    fixed = TRUE
  )
})
