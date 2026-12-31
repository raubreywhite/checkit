pushed <- function(repo, ref) {
  return(git_in(repo$remote, "rev-parse", "--verify", ref)$status == 0)
}

test_that("a good commit goes out and a faulty one does not", {
  repo <- fake_repository()
  out <- git_in(repo$home, "push", "origin", "main")
  expect_identical(out$status, 0)
  expect_true("0 findings." %in% out$out)

  bad <- commit_all(repo$home, list("R/one.R" = faulty_code))
  out <- git_in(repo$home, "push", "origin", "main")
  expect_false(out$status == 0)
  expect_match(out$out, "R/one.R:1  undesirable_function_linter", all = FALSE)
  expect_match(out$out, "The push stopped", all = FALSE)
  expect_false(head_of(repo$remote, "main") == bad)
})

test_that("the hook reads the commit and not the folder", {
  repo <- fake_repository()
  writeLines(faulty_code, file.path(repo$home, "R/one.R"))
  expect_identical(git_in(repo$home, "push", "origin", "main")$status, 0)

  commit_all(repo$home)
  writeLines(good_code, file.path(repo$home, "R/one.R"))
  expect_false(git_in(repo$home, "push", "origin", "main")$status == 0)
})

test_that("the hook reads the branch or the tag that goes out, and not HEAD", {
  repo <- fake_repository()
  git_in(repo$home, "checkout", "--quiet", "-b", "other")
  commit_all(repo$home, list("R/one.R" = faulty_code))
  git_in(repo$home, "tag", "-a", "v1", "-m", "A tag")
  git_in(repo$home, "checkout", "--quiet", "main")
  for (ref in c("other", "v1")) {
    expect_false(git_in(repo$home, "push", "origin", ref)$status == 0)
    expect_false(pushed(repo, ref))
  }
  git_in(repo$home, "tag", "-a", "v2", "-m", "A tag")
  out <- git_in(repo$home, "push", "origin", "main", "v2")
  expect_identical(out$status, 0)
  expect_identical(sum(out$out == "0 findings."), 2L)
  expect_true(pushed(repo, "v2"))
})

test_that("a deleted branch and another repository pass without a check", {
  repo <- fake_repository()
  git_in(repo$home, "push", "origin", "main:old")
  commit_all(repo$home, list("R/one.R" = faulty_code))
  out <- git_in(repo$home, "push", "origin", ":old")
  expect_identical(out$status, 0)
  expect_false(pushed(repo, "old"))

  other <- fake_repository("on: push")
  commit_all(other$home, list("R/one.R" = faulty_code))
  out <- git_in(other$home, "push", "origin", "main")
  expect_identical(out$status, 0)
  expect_no_match(out$out, "checkit:")
})

test_that("without checkit or the internet the hook says so and the push goes out", {
  repo <- fake_repository()
  commit_all(repo$home, list("R/one.R" = faulty_code))
  unlink(repo$github, recursive = TRUE)
  out <- git_in(repo$home, "push", "origin", "main:a")
  expect_identical(out$status, 0)
  expect_match(out$out, "There is no connection to GitHub", all = FALSE)

  writeLines(c("#!/bin/sh", "exit 1"), file.path(repo$bin, "Rscript"))
  out <- git_in(repo$home, "push", "origin", "main:b")
  expect_identical(out$status, 0)
  expect_match(out$out, "checkit is not installed", all = FALSE)
})

test_that("the hook of the repository runs too, and can stop the push", {
  repo <- fake_repository()
  own <- file.path(repo$home, ".git", "hooks", "pre-push")
  dir.create(dirname(own), FALSE)
  seen <- withr::local_tempfile()
  writeLines(c("#!/bin/sh", paste("cat >", shQuote(seen))), own)
  Sys.chmod(own, "755")
  expect_identical(git_in(repo$home, "push", "origin", "main")$status, 0)
  expect_match(readLines(seen), paste("^refs/heads/main", head_of(repo$home)))

  writeLines(c("#!/bin/sh", "exit 3"), own)
  out <- git_in(repo$home, "push", "origin", "main:next")
  expect_false(out$status == 0)
  expect_false(pushed(repo, "next"))
})

test_that("the note goes out with its commit, also after a push from another clone", {
  repo <- fake_repository()
  notes <- "refs/notes/checkit"
  git_in(repo$home, "push", "origin", "main")
  expect_false(pushed(repo, notes))
  suppressMessages(certify_offline(repo$home))
  git_in(repo$home, "push", "origin", "main:a")
  expect_length(note_of(repo$remote, head_of(repo$home)), 4)

  clone <- withr::local_tempdir()
  system2("git", c("clone", "--quiet", shQuote(repo$remote), shQuote(clone)))
  git_in(clone, "checkout", "--quiet", "-b", "b", "origin/a")
  sha <- commit_all(clone)
  suppressMessages(certify_offline(clone))
  expect_identical(git_in(clone, "push", "origin", "b")$status, 0)
  expect_length(note_of(repo$remote, sha), 4)
  expect_length(note_of(repo$remote, head_of(repo$home)), 4)
})

test_that("a push from a linked worktree is checked", {
  repo <- fake_repository()
  tree <- file.path(withr::local_tempdir(), "tree")
  git_in(repo$home, "worktree", "add", "--quiet", "-b", "side", tree)
  commit_all(tree, list("R/one.R" = faulty_code))
  expect_false(git_in(tree, "push", "origin", "side")$status == 0)
  # git gives the hook GIT_DIR when the caller names the folder.
  git_dir <- paste0("--git-dir=", file.path(repo$home, ".git"))
  out <- git_in(repo$home, git_dir, "push", "origin", "main")
  expect_identical(out$status, 0)
})

version_files <- function(version) {
  return(list(
    DESCRIPTION = c("Package: fakepkg", paste("Version:", version)),
    "NEWS.md" = paste("# fakepkg", version)
  ))
}

test_that("the hook compares the version with the commit of the remote", {
  repo <- fake_repository()
  home <- repo$home
  push <- function(ref = "main") return(git_in(home, "push", "origin", ref))
  commit_all(home, version_files("2026.8.6"))
  expect_identical(push()$status, 0)

  changed <- list("R/two.R" = c("two <- function() {", "  return(2)", "}"))
  commit_all(home, changed)
  out <- push()
  expect_false(out$status == 0)
  expect_match(out$out, "Version 2026.8.6 is not higher", all = FALSE)

  # A new branch has no commit on the remote, so main is the base.
  expect_false(push("main:next")$status == 0)

  # The version goes up in one commit, and the code changes in a later one.
  commit_all(home, version_files("2026.8.7"))
  commit_all(home, list("R/two.R" = good_code))
  expect_identical(push()$status, 0)

  # A tag on an old commit changes nothing.
  git_in(home, "tag", "old", "HEAD~3")
  expect_identical(push("old")$status, 0)
})

test_that("certify() compares the version with the default branch of the remote", {
  repo <- fake_repository()
  commit_all(repo$home, version_files("2026.8.6"))
  git_in(repo$home, "push", "origin", "main")
  commit_all(repo$home, list("R/two.R" = good_code))
  expect_error(certify_offline(repo$home), "has findings")
  commit_all(repo$home, version_files("2026.8.7"))
  expect_message(certify_offline(repo$home), "^Certified")
})

test_that("two branches with one commit are each compared with their own commit", {
  repo <- fake_repository()
  home <- repo$home
  old <- commit_all(home, version_files("2026.8.6"))
  new <- commit_all(home, version_files("2026.8.7"))
  git_in(home, "push", "--no-verify", "origin", paste0(old, ":refs/heads/a"))
  git_in(home, "push", "--no-verify", "origin", paste0(new, ":refs/heads/b"))
  commit_all(home, c(version_files("2026.8.7"), list("R/two.R" = good_code)))
  expect_identical(git_in(home, "push", "origin", "main:a")$status, 0)
  git_in(home, "push", "--no-verify", "--force", "origin", paste0(old, ":a"))
  out <- git_in(home, "push", "origin", "main:a", "main:b")
  expect_false(out$status == 0)
  expect_match(out$out, "Version 2026.8.7 is not higher", all = FALSE)
})

test_that("the path of the remote can be relative", {
  repo <- fake_repository()
  home <- repo$home
  link <- file.path(dirname(home), "remote-link")
  file.symlink(repo$remote, link)
  withr::defer(unlink(link))
  git_in(home, "remote", "set-url", "origin", "../remote-link")
  commit_all(home, version_files("2026.8.6"))
  expect_identical(git_in(home, "push", "origin", "main")$status, 0)
  commit_all(home, list("R/two.R" = good_code))
  expect_false(git_in(home, "push", "origin", "main:next")$status == 0)

  commit_all(home, version_files("2026.8.7"))
  suppressMessages(certify_offline(home))
  expect_identical(git_in(home, "push", "origin", "main:next")$status, 0)
  expect_length(note_of(repo$remote, head_of(home)), 4)
})

test_that("a forced push back to an older version stops", {
  repo <- fake_repository()
  old <- commit_all(repo$home, version_files("2026.8.6"))
  commit_all(repo$home, version_files("2026.8.7"))
  git_in(repo$home, "push", "--no-verify", "origin", "main")
  back <- paste0(old, ":main")
  out <- git_in(repo$home, "push", "--force", "origin", back)
  expect_false(out$status == 0)
  expect_match(out$out, "is not higher than 2026.8.7", all = FALSE)
})

test_that("the hook certifies by itself only when git config says so", {
  repo <- fake_repository()
  run <- file.path(dirname(repo$bin), "run.R")
  code <- readLines(run)
  # The hook gets this function in place of certify_push().
  stand_in <- function(body) {
    writeLines(
      c(
        code[1],
        sprintf(
          "assignInNamespace('certify_push', function(path) { %s }, 'checkit')",
          body
        ),
        code[-1]
      ),
      run
    )
  }
  note <- function() {
    git_in(repo$remote, "notes", "--ref=checkit", "show", "main")$status == 0
  }

  stand_in("stop('It ran.')")
  expect_identical(git_in(repo$home, "push", "origin", "main")$status, 0)

  git_in(repo$home, "config", "checkit.certify", "true")
  last <- head_of(repo$remote, "main")
  commit_all(repo$home)
  out <- git_in(repo$home, "push", "origin", "main")
  expect_false(out$status == 0)
  expect_match(out$out, "did not pass", all = FALSE)
  expect_identical(head_of(repo$remote, "main"), last)

  # Status 3 means that this computer cannot certify.
  stand_in("quit(status = 3)")
  expect_identical(git_in(repo$home, "push", "origin", "main")$status, 0)
  expect_false(note())

  stand_in(
    "system2('git', c('-C', shQuote(path), 'notes', '--ref=checkit', 'add', '-m', 'x'))"
  )
  commit_all(repo$home)
  expect_identical(git_in(repo$home, "push", "origin", "main")$status, 0)
  expect_true(note())

  # certify() took another commit, so no note goes out for this one.
  stand_in("NULL")
  commit_all(repo$home)
  expect_identical(git_in(repo$home, "push", "origin", "main")$status, 0)
  expect_false(note())

  # A branch that is not checked out.
  stand_in("stop('It ran.')")
  git_in(repo$home, "checkout", "--quiet", "-b", "other")
  commit_all(repo$home)
  git_in(repo$home, "checkout", "--quiet", "main")
  expect_identical(git_in(repo$home, "push", "origin", "other")$status, 0)
})
