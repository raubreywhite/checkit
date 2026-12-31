# Throwaway git repositories for the tests of certify() and the pre-push hook.

faulty_code <- "one <- function(x) sapply(x, identity)"
good_code <- c("one <- function(x) {", "  return(x)", "}")
checkit_sha <- strrep("a", 40)

git_in <- function(home, ...) {
  out <- suppressWarnings(system2(
    "git",
    shQuote(c("-C", home, ...)),
    stdout = TRUE,
    stderr = TRUE
  ))
  return(list(status = c(attr(out, "status"), 0)[1], out = as.character(out)))
}

head_of <- function(home, ref = "HEAD") {
  return(git_in(home, "rev-parse", ref)$out)
}

commit_all <- function(home, files = list()) {
  for (f in names(files)) {
    writeLines(files[[f]], file.path(home, f))
  }
  git_in(home, "add", "-A")
  git_in(home, "commit", "--quiet", "--allow-empty", "-m", "A commit")
  return(head_of(home))
}

caller_workflow <- function(uses = "raubreywhite/rwtemplate", with = NULL) {
  return(c(
    "on: push",
    "jobs:",
    "  r-package:",
    paste0("    uses: ", uses, "/.github/workflows/r-package.yml@main"),
    if (length(with) > 0) c("    with:", paste0("      ", with))
  ))
}

# A package in a repository with one commit, a local bare remote with the name
# origin, and the hook. The hook gets the checkit of this session, without the
# pkgdown check, and a local repository in place of checkit on GitHub.
fake_repository <- function(
  workflow = caller_workflow(),
  env = parent.frame()
) {
  testthat::skip_on_os("windows")
  testthat::skip_if(Sys.which("git") == "", "git is not installed")
  work <- withr::local_tempdir(.local_envir = env)
  bin <- file.path(work, "bin")
  hooks <- file.path(work, "hooks")
  dir.create(bin)
  dir.create(hooks)

  hook <- file.path(hooks, "pre-push")
  file.copy(system.file("hooks", "pre-push", package = "checkit"), hook)
  Sys.chmod(hook, "755")

  pkg_path <- getNamespaceInfo(asNamespace("checkit"), "path")
  load <- if (file.exists(file.path(pkg_path, "Meta", "package.rds"))) {
    sprintf(
      "loadNamespace('checkit', lib.loc = %s)",
      deparse(dirname(pkg_path))
    )
  } else {
    sprintf("pkgload::load_all(%s, quiet = TRUE)", deparse(pkg_path))
  }
  writeLines(
    c(
      sprintf("invisible(%s)", load),
      "assignInNamespace('check_pkgdown_config', function() character(), 'checkit')",
      "code <- commandArgs(TRUE)[1]",
      "commandArgs <- function(...) base::commandArgs(TRUE)[-1]",
      "eval(parse(text = code))"
    ),
    file.path(work, "run.R")
  )
  rscript <- file.path(bin, "Rscript")
  writeLines(
    c(
      "#!/bin/sh",
      "shift",
      paste(
        "exec",
        shQuote(file.path(R.home("bin"), "Rscript")),
        shQuote(file.path(work, "run.R")),
        "\"$@\""
      )
    ),
    rscript
  )
  Sys.chmod(rscript, "755")

  github <- file.path(work, "github")
  config <- file.path(work, "gitconfig")
  writeLines(
    c(
      "[user]",
      "  name = A",
      "  email = a@example.com",
      "[init]",
      "  defaultBranch = main",
      "[core]",
      paste("  hooksPath =", hooks),
      paste0("[url \"", github, "\"]"),
      "  insteadOf = https://github.com/raubreywhite/checkit"
    ),
    config
  )
  withr::local_envvar(
    GIT_CONFIG_GLOBAL = config,
    PATH = paste(bin, Sys.getenv("PATH"), sep = ":"),
    R_LIBS = paste(.libPaths(), collapse = ":"),
    .local_envir = env
  )
  system2("git", c("init", "--quiet", "--bare", shQuote(github)))

  remote <- file.path(work, "remote")
  system2("git", c("init", "--quiet", "--bare", shQuote(remote)))
  home <- fake_package(env = env)
  dir.create(file.path(home, ".github", "workflows"), recursive = TRUE)
  git_in(home, "init", "--quiet")
  git_in(home, "remote", "add", "origin", remote)
  commit_all(home, list(".github/workflows/check.yml" = workflow))
  return(list(home = home, remote = remote, github = github, bin = bin))
}

# certify() without the internet: the steps that need it do nothing, and `calls`
# gets the arguments of each R CMD check.
certify_offline <- function(home, ..., check = function(...) NULL) {
  local_mocked_bindings(
    checkit_revision = function() return(checkit_sha),
    check_pkgdown_config = function() return(character()),
    quit_r = function(status) return(NULL),
    install_dependencies = function(...) return(NULL),
    run_r_cmd_check = check
  )
  utils::capture.output(sha <- certify(home, ...))
  return(sha)
}

note_of <- function(home, ref = "HEAD") {
  out <- git_in(home, "notes", "--ref=checkit", "show", ref)
  return(if (out$status == 0) out$out)
}
