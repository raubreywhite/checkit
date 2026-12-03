test_that("default_scope gives each element of the scope", {
  p <- file_project()
  write_lines(p$home, "R/b.R", "y <- 1")
  write_lines(p$home, "R/sub/a.R", "z <- 1")
  write_lines(p$home, "R/notes.txt", "x")
  write_lines(p$home, "data/raw.csv", "a,b")
  write_lines(p$home, "data/old.frozen.md5", "x")
  write_lines(p$home, "archive/x.R", "x <- 1")
  freeze("data", "data/data.frozen.md5", home = p$home)
  write_lines(p$home, "data/new.csv", "c,d")
  files <- default_scope(p$home, "archive")
  expect_identical(
    names(files),
    c(
      "entries",
      "code",
      "scripts",
      "scripts_sorted",
      "exempt_paths",
      "changelog_code",
      "frozen"
    )
  )
  expect_false(any(startsWith(files$entries, "archive")))
  expect_setequal(files$code, c("R/b.R", "R/ok.R", "R/sub/a.R"))
  expect_identical(files$scripts, files$code)
  expect_identical(files$scripts_sorted, c("R/b.R", "R/ok.R", "R/sub/a.R"))
  expect_setequal(files$exempt_paths, c("R", "README.md"))
  expect_identical(files$changelog_code, "^R/")
  manifests <- vapply(files$frozen, function(x) return(x$manifest), "")
  expect_setequal(manifests, c("data/data.frozen.md5", "data/old.frozen.md5"))
  for (x in files$frozen) {
    expect_setequal(x$covers, c("data/new.csv", "data/raw.csv"))
    expect_true("missing_detail" %in% names(x))
    expect_null(x$missing_detail)
  }
})

test_that("default_scope covers the files of the top folder for a manifest there", {
  p <- file_project()
  freeze(c("R", "README.md"), "top.frozen.md5", home = p$home)
  files <- default_scope(p$home)
  expect_identical(files$frozen[[1]]$manifest, "top.frozen.md5")
  expect_setequal(
    files$frozen[[1]]$covers,
    c("checkit.yml", "R/ok.R", "README.md")
  )
  found <- file_findings(p)
  expect_identical(
    rule_lines(found, "frozen_versions_unchanged"),
    paste(
      "FAIL checkit.yml checkit.yml: added after checkit::freeze() wrote",
      "top.frozen.md5. Fix: put the files back as they were, or run",
      "checkit::freeze() again to record the change as intended."
    )
  )
})

test_that("default_scope leaves .git out of covers, so a top-level manifest passes in a git repository", {
  skip_if_not(nzchar(Sys.which("git")), "git is not installed")
  p <- file_project()
  git_commit_all(p$home)
  freeze(
    c("R", "README.md", "checkit.yml"),
    "top.frozen.md5",
    home = p$home
  )
  files <- default_scope(p$home)
  expect_setequal(
    files$frozen[[1]]$covers,
    c("checkit.yml", "R/ok.R", "README.md")
  )
  found <- file_findings(p)
  expect_identical(
    rule_lines(found, "frozen_versions_unchanged"),
    paste(
      "PASS  no file of a frozen manifest changed, came or went after",
      "checkit::freeze()"
    )
  )
})
