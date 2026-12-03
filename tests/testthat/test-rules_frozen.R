# A project with data/a.csv and data/b.csv, frozen by freeze() in
# data/data.frozen.md5. Returns the list of file_project().
frozen_project <- function(env = parent.frame()) {
  p <- file_project(env = env)
  write_lines(p$home, "data/a.csv", "a,1")
  write_lines(p$home, "data/b.csv", "b,2")
  freeze("data", "data/data.frozen.md5", home = p$home)
  return(p)
}

frozen_fix <- paste(
  "Fix: put the files back as they were, or run checkit::freeze() again to",
  "record the change as intended."
)

# The FAIL line of rule_lines() for a change `what` of the file `file` of
# data/data.frozen.md5.
frozen_line <- function(file, what) {
  return(paste0(
    "FAIL ",
    file,
    " ",
    file,
    ": ",
    what,
    " after checkit::freeze() wrote data/data.frozen.md5. ",
    frozen_fix
  ))
}

test_that("frozen_versions_unchanged passes a project whose manifest matches its files", {
  p <- frozen_project()
  found <- file_findings(p)
  expect_rule_green("frozen_versions_unchanged", found)
  expect_identical(
    rule_lines(found, "frozen_versions_unchanged"),
    paste(
      "PASS  no file of a frozen manifest changed, came or went after",
      "checkit::freeze()"
    )
  )
})

test_that("frozen_versions_unchanged fails a changed file", {
  p <- frozen_project()
  write_lines(p$home, "data/a.csv", "a,99")
  found <- file_findings(p)
  expect_rule_red("frozen_versions_unchanged", found)
  expect_identical(
    rule_lines(found, "frozen_versions_unchanged"),
    frozen_line("data/a.csv", "changed")
  )
})

test_that("frozen_versions_unchanged fails a removed file", {
  p <- frozen_project()
  unlink(file.path(p$home, "data", "b.csv"))
  found <- file_findings(p)
  expect_rule_red("frozen_versions_unchanged", found)
  expect_identical(
    rule_lines(found, "frozen_versions_unchanged"),
    frozen_line("data/b.csv", "removed")
  )
})

test_that("frozen_versions_unchanged fails an added file", {
  p <- frozen_project()
  write_lines(p$home, "data/sub/.c.csv", "c,3")
  found <- file_findings(p)
  expect_rule_red("frozen_versions_unchanged", found)
  expect_identical(
    rule_lines(found, "frozen_versions_unchanged"),
    frozen_line("data/sub/.c.csv", "added")
  )
})

test_that("frozen_versions_unchanged fails a malformed manifest", {
  p <- frozen_project()
  manifest <- file.path(p$home, "data", "data.frozen.md5")
  writeLines(c(readLines(manifest), "", "not a line"), manifest)
  found <- file_findings(p)
  expect_rule_red("frozen_versions_unchanged", found)
  expect_identical(
    rule_lines(found, "frozen_versions_unchanged"),
    paste(
      "FAIL data/data.frozen.md5 data/data.frozen.md5: line 4 is not",
      "\"<md5>  <path>\" of checkit::freeze().",
      frozen_fix
    )
  )
})

test_that("frozen_versions_unchanged fails a missing required manifest", {
  p <- frozen_project()
  scope <- function(path, ignore) {
    files <- default_scope(path, ignore)
    files$frozen <- c(
      files$frozen,
      list(
        list(
          manifest = "old/old.frozen.md5",
          covers = character(0),
          missing_detail = "old/old.frozen.md5: missing, and old is frozen"
        ),
        list(
          manifest = "new/new.frozen.md5",
          covers = character(0),
          missing_detail = NULL
        )
      )
    )
    return(files)
  }
  found <- file_findings(p, scope = scope)
  expect_rule_red("frozen_versions_unchanged", found)
  expect_identical(
    rule_lines(found, "frozen_versions_unchanged"),
    paste(
      "FAIL old/old.frozen.md5 old/old.frozen.md5: missing, and old is",
      "frozen.",
      frozen_fix
    )
  )
})

test_that("frozen_versions_unchanged gives the missing manifests first, then each manifest in radix order, and names writer", {
  p <- frozen_project()
  write_lines(p$home, "aux/x.txt", "x")
  freeze("aux", "aux/aux.frozen.md5", home = p$home)
  write_lines(p$home, "aux/x.txt", "y")
  write_lines(p$home, "data/a.csv", "a,99")
  write_lines(p$home, "data/0.csv", "0")
  unlink(file.path(p$home, "data", "b.csv"))
  rule <- general_rules(list(
    frozen_versions_unchanged = list(writer = "own::writer()")
  ))$frozen_versions_unchanged
  files <- default_scope(p$home)
  files$frozen <- c(
    rev(files$frozen),
    list(list(manifest = "m.md5", covers = "x", missing_detail = "m: missing"))
  )
  found <- rule$fn(p$home, files)
  expect_identical(
    found$path,
    c("m.md5", "aux/x.txt", "data/0.csv", "data/a.csv", "data/b.csv")
  )
  expect_identical(
    found$detail[1:3],
    c(
      "m: missing",
      "aux/x.txt: changed after own::writer() wrote aux/aux.frozen.md5",
      "data/0.csv: added after own::writer() wrote data/data.frozen.md5"
    )
  )
})

test_that("frozen_versions_unchanged reads a CR LF .R file as its LF text", {
  p <- file_project()
  writeBin(charToRaw("x <- 1\n"), file.path(p$home, "R", "ok.R"))
  freeze("R", "R/r.frozen.md5", home = p$home)
  writeBin(charToRaw("x <- 1\r\n"), file.path(p$home, "R", "ok.R"))
  expect_rule_green("frozen_versions_unchanged", file_findings(p))
})
