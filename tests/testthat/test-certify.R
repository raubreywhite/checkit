test_that("certify() writes a note that names the commit, checkit, R and the date", {
  repo <- fake_repository()
  sha <- suppressMessages(certify_offline(repo$home))
  expect_identical(sha, head_of(repo$home))
  expect_identical(
    note_of(repo$home),
    c(
      paste("commit:", sha),
      paste("checkit:", checkit_sha),
      paste("R:", getRversion()),
      paste("date:", Sys.Date())
    )
  )
})

test_that("a finding in the commit gives no note, also when the folder has the repair", {
  repo <- fake_repository()
  commit_all(repo$home, list("R/one.R" = faulty_code))
  expect_error(certify_offline(repo$home), "has findings")
  writeLines(good_code, file.path(repo$home, "R/one.R"))
  expect_error(
    suppressMessages(certify_offline(repo$home)),
    "has findings"
  )
  expect_null(note_of(repo$home))
})

test_that("a change without a commit is named, and the commit gets its note", {
  repo <- fake_repository()
  writeLines(faulty_code, file.path(repo$home, "R/one.R"))
  expect_message(
    expect_message(certify_offline(repo$home), "not certified:\n M R/one.R"),
    "^Certified"
  )
  expect_length(note_of(repo$home), 4)
  expect_identical(readLines(file.path(repo$home, "R/one.R")), faulty_code)
})

test_that("a failed R CMD check gives no note", {
  repo <- fake_repository()
  fail <- function(...) stop("R CMD check failed")
  expect_error(certify_offline(repo$home, check = fail), "R CMD check failed")
  expect_null(note_of(repo$home))
})

test_that("strict_numbers runs the tests once more as an older processor", {
  repo <- fake_repository()
  seen <- character()
  record <- function(..., env = character()) {
    seen <<- c(seen, paste(c("run", names(env), env), collapse = " "))
    return(NULL)
  }
  suppressMessages(certify_offline(repo$home, check = record))
  expect_identical(seen, "run")
  suppressMessages(
    certify_offline(repo$home, strict_numbers = TRUE, check = record)
  )
  expect_identical(seen, c("run", "run", "run OPENBLAS_CORETYPE Prescott"))
})

test_that("a package without the shared workflow gets no note", {
  repo <- fake_repository("on: push")
  expect_error(certify_offline(repo$home), "does not call the shared workflow")
})

test_that("checkit without a commit of its own cannot certify", {
  local_mocked_bindings(
    packageDescription = function(...) return(list(Version = "1")),
    .package = "utils"
  )
  expect_error(checkit_revision(), "has none")
})

test_that("a missing system package is an error", {
  expect_no_error(stop_without_system_packages(NULL))
  expect_error(
    suppressWarnings(stop_without_system_packages("no-such-package-x")),
    "Install the system package no-such-package-x"
  )
  skip_if(Sys.which("dpkg") == "", "dpkg is not installed")
  expect_no_error(stop_without_system_packages("bash"))
  # The shell does not run what the input holds.
  file <- withr::local_tempfile()
  expect_error(stop_without_system_packages(paste0("bash;touch${IFS}", file)))
  expect_false(file.exists(file))
})

test_that("the repository is that of the workflow inputs", {
  expect_identical(
    workflow_repos(list(cran = "https://example.com")),
    c(CRAN = "https://example.com")
  )
  expect_match(workflow_repos(list()), "/latest$")
  expect_match(workflow_repos(list("use-public-rspm" = TRUE)), "/latest$")
  expect_identical(
    workflow_repos(list("use-public-rspm" = FALSE)),
    c(CRAN = "https://cloud.r-project.org")
  )
  expect_match(
    workflow_repos(list("cran-snapshot" = "2026-07-23")),
    "/2026-07-23$"
  )
})

test_that("the clean R has only the packages that come with R", {
  skip_on_os("windows")
  home <- clean_r_home(withr::local_tempdir())
  out <- withr::with_envvar(
    c(RHOME = home, R_HOME = NA),
    system2(
      file.path(home, "bin", "Rscript"),
      c("-e", shQuote("cat(.Library, list.files(.Library), sep = '\\n')")),
      stdout = TRUE
    )
  )
  expect_identical(
    normalizePath(out[1]),
    normalizePath(file.path(home, "library"))
  )
  expect_true(all(c("base", "stats") %in% out))
  expect_false("testthat" %in% out)
})

test_that("each input of the workflow goes to its argument of check_package()", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, ".github", "workflows"), recursive = TRUE)
  writeLines(
    caller_workflow(
      "papadopoulos-lab/pptemplate",
      c("max-loc: 7", "cran-snapshot: \"2026-07-23\"", "lint-allowlist: a")
    ),
    file.path(home, ".github", "workflows", "check.yaml")
  )
  got <- NULL
  check <- check_package
  body(check) <- quote(got <<- list(path, max_loc, lint_allowlist, base))
  environment(check) <- environment()
  local_mocked_bindings(check_package = check)
  check_with_inputs(home, workflow_inputs(home), "abc")
  expect_identical(got, list(home, 7L, "a", "abc"))
})

# The commands of a step of the workflow. The file is not in the built package.
workflow_step <- function(job, name) {
  yml <- test_path("..", "..", ".github", "workflows", "r-package.yml")
  skip_if_not(file.exists(yml), "The workflow is not here")
  jobs <- yaml::read_yaml(yml)$jobs
  steps <- unlist(lapply(jobs[job], `[[`, "steps"), recursive = FALSE)
  names <- vapply(steps, function(s) paste0("", s$name)[1], character(1))
  return(steps[[which(names == name)]]$run)
}

# Reads the note as GitHub does, on a clone of the remote.
is_certified <- function(repo, sha, checkit = checkit_sha) {
  script <- withr::local_tempfile(
    lines = workflow_step("static-checks", "Read the note of the pushed commit")
  )
  clone <- withr::local_tempdir()
  system2("git", c("clone", "--quiet", shQuote(repo$remote), shQuote(clone)))
  result <- withr::local_tempfile(lines = character())
  withr::local_dir(clone)
  withr::local_envvar(
    GITHUB_SHA = sha,
    CHECKIT_SHA = checkit,
    GITHUB_OUTPUT = result,
    GITHUB_STEP_SUMMARY = withr::local_tempfile()
  )
  # GitHub runs a step with bash -e.
  status <- system2("bash", c("-e", script), stdout = FALSE, stderr = FALSE)
  expect_identical(status, 0L)
  return(identical(readLines(result), "certified=true"))
}

test_that("a note that git combined from two certificates is not a certificate", {
  repo <- fake_repository()
  home <- repo$home
  sha <- head_of(home)
  certificate <- function(commit, checkit) {
    return(c(
      paste("commit:", commit),
      paste("checkit:", checkit),
      "R: 4.6.2",
      "date: 2026-12-31"
    ))
  }
  write_note <- function(lines) {
    file <- withr::local_tempfile(lines = lines)
    git_in(home, "notes", "--ref=checkit", "add", "-f", "-F", file, sha)
    git_in(home, "push", "--no-verify", "origin", "main", "+refs/notes/checkit")
  }
  good <- certificate(sha, checkit_sha)
  write_note(good)
  expect_true(is_certified(repo, sha))
  other <- certificate(strrep("e", 40), checkit_sha)
  write_note(c(certificate(sha, strrep("b", 40)), "", other))
  expect_false(is_certified(repo, sha))
  write_note(c(good, "", other))
  expect_false(is_certified(repo, sha))
})

test_that("the note skips R CMD check only", {
  yml <- test_path("..", "..", ".github", "workflows", "r-package.yml")
  skip_if_not(file.exists(yml), "The workflow is not here")
  jobs <- yaml::read_yaml(yml)$jobs
  expect_identical(names(jobs), c("static-checks", "R-CMD-check", "pkgdown"))
  expect_null(jobs[["static-checks"]][["if"]])
  expect_identical(
    jobs[["R-CMD-check"]][["if"]],
    "needs.static-checks.outputs.certified != 'true'"
  )
})

test_that("the workflow gives each system package to apt-get as it is", {
  skip_on_os("windows")
  script <- withr::local_tempfile(
    lines = workflow_step("R-CMD-check", "Install the system packages")
  )
  bin <- withr::local_tempdir()
  writeLines(
    c("#!/bin/sh", "printf '%s\\n' \"$*\""),
    file.path(bin, "sudo")
  )
  Sys.chmod(file.path(bin, "sudo"), "755")
  withr::local_dir(bin)
  withr::local_envvar(
    PATH = paste(bin, Sys.getenv("PATH"), sep = ":"),
    SYSTEM_PACKAGES = "one s* -o"
  )
  out <- system2("bash", c("-e", script), stdout = TRUE)
  expect_identical(
    out[2],
    "apt-get install -y --no-install-recommends -- one s* -o"
  )
})

test_that("GitHub accepts the note of the pushed commit and of its own checkit only", {
  repo <- fake_repository()
  first <- head_of(repo$home)
  git_in(repo$home, "push", "origin", "main")
  expect_false(is_certified(repo, first))

  suppressMessages(certify_offline(repo$home))
  expect_identical(git_in(repo$home, "push", "origin", "main:next")$status, 0)
  expect_true(is_certified(repo, first))
  expect_false(is_certified(repo, first, strrep("b", 40)))
  expect_false(is_certified(repo, first, ""))
})

test_that("GitHub does not accept a note that a rebase copied", {
  repo <- fake_repository()
  home <- repo$home
  git_in(home, "checkout", "--quiet", "-b", "work")
  old <- commit_all(home, list("R/two.R" = character()))
  suppressMessages(certify_offline(home))
  git_in(home, "checkout", "--quiet", "main")
  commit_all(home, list("README.md" = "Words."))
  git_in(home, "config", "notes.rewriteRef", "refs/notes/checkit")
  git_in(home, "rebase", "--quiet", "main", "work")
  new <- head_of(home)
  expect_false(new == old)
  expect_identical(note_of(home)[1], paste("commit:", old))
  expect_identical(git_in(home, "push", "origin", "work")$status, 0)
  expect_false(is_certified(repo, new))
})

test_that("the hook tells an unfit computer from a failed check", {
  status <- NULL
  latest <- checkit_sha
  local_mocked_bindings(
    checkit_revision = function() return(checkit_sha),
    git = function(...) return(paste0(latest, "\tHEAD")),
    quit_r = function(x) status <<- x,
    certify = function(path) stop("R CMD check failed, so there is no note.")
  )
  expect_error(certify_push("."), "R CMD check failed")
  expect_null(status)

  latest <- strrep("b", 40)
  expect_message(certify_push("."), "not the checkit on GitHub")
  expect_identical(status, 3)

  status <- NULL
  local_mocked_bindings(git = function(...) stop("No connection"))
  expect_message(certify_push("."), "GitHub did not answer")
  expect_identical(status, 3)

  status <- NULL
  local_mocked_bindings(
    git = function(...) return(checkit_sha),
    certify = function(path) {
      return(suppressWarnings(stop_without_system_packages(
        "no-such-package-x"
      )))
    }
  )
  expect_message(certify_push("."), "Install the system package")
  expect_identical(status, 3)
})
