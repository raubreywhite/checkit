fault <- function(new, old, today = "2026-12-31") {
  return(version_fault(new, old, as.Date(today)))
}

test_that("the version is higher than before, and at most today", {
  expect_identical(fault("2026.12.31", "2026.12.30"), character())
  expect_identical(fault("2026.12.9", "2026.8.30"), character())
  expect_match(fault("2026.12.30", "2026.12.30"), "not higher.*Use 2026.12.31 ")
  expect_match(fault("2026.9.30", "2026.10.1"), "not higher than 2026.10.1")
  expect_match(fault("2027.1.1", "2026.12.30"), "further ahead.*2026.12.31 ")
})

test_that("after a version of today or later comes the next day", {
  expect_identical(fault("2027.1.12", "2027.1.11"), character())
  expect_match(fault("2027.1.13", "2027.1.11"), "further ahead.*2027.1.12 ")
  expect_match(fault("2027.2.1", "2027.1.11"), "further ahead")
  expect_identical(fault("2027.2.1", "2027.1.31"), character())
  expect_match(fault("2027.1.32", "2027.1.31"), "not a date.*Use 2027.2.1 ")
  expect_match(fault("2026.12.31", "2026.12.31"), "Use 2027.1.1 ")
})

test_that("a push after midnight can have the version of the day before", {
  expect_identical(
    fault("2026.12.31", "2026.12.30", "2027-01-01"),
    character()
  )
  local_mocked_bindings(
    Sys.time = function() return(as.POSIXct("2026-12-31 23:30", tz = "UTC")),
    .package = "base"
  )
  expect_identical(release_day(), as.Date("2027-01-01"))
})

test_that("the version keeps its form and has no leading zeroes", {
  expect_identical(fault("26.12.31", "26.12.30"), character())
  expect_match(fault("2026.12.31", "26.12.30"), "write the year.*26.12.31 ")
  expect_match(fault("26.12.31", "2026.12.30"), "write the year.*2026.12.31 ")
  expect_match(fault("2026.08.06", "2026.8.5"), "not a date")
  expect_match(fault("2026.12", "2026.8.5"), "not a date")
  expect_identical(fault("2026.12.31", "0.3.4"), character())
})

test_that("a version that is not a date is followed by the next month", {
  expect_identical(fault("27.4.1", "27.3.54"), character())
  expect_match(fault("27.3.55", "27.3.54"), "Use 27.4.1 ")
  expect_match(fault("26.12.41", "26.12.40"), "Use 27.1.1 ")
})

# A package of version 2026.8.6 in a repository, and its first commit.
versioned_package <- function(env = parent.frame()) {
  repo <- fake_repository(env = env)
  files <- list(
    DESCRIPTION = c("Package: fakepkg", "Version: 2026.8.6"),
    "NEWS.md" = "# fakepkg 2026.8.6",
    ".Rbuildignore" = c("^\\.github$", "^dev$", "")
  )
  return(list(home = repo$home, base = commit_all(repo$home, files)))
}

version_findings <- function(p, base = p$base) {
  withr::local_dir(p$home)
  utils::capture.output(found <- check_version(base))
  return(found)
}

test_that("changed code needs a new version and a heading in NEWS.md", {
  p <- versioned_package()
  expect_identical(version_findings(p), character())
  commit_all(p$home, list("R/one.R" = faulty_code))
  expect_match(version_findings(p), "Version 2026.8.6 is not higher")
  description <- c("Package: fakepkg", "Version: 2026.8.7")
  commit_all(p$home, list(DESCRIPTION = description))
  expect_match(version_findings(p), "NEWS.md does not name version 2026.8.7")
  commit_all(p$home, list("NEWS.md" = "# fakepkg 2026.8.7"))
  expect_identical(version_findings(p), character())
})

test_that("files outside the built package need no new version", {
  p <- versioned_package()
  dir.create(file.path(p$home, "dev"))
  commit_all(
    p$home,
    list(".github/workflows/check.yml" = "on: push", "dev/a.R" = "x")
  )
  expect_identical(version_findings(p), character())
})

test_that("a new package and a package without a remote pass", {
  p <- versioned_package()
  # The remote has no commit yet.
  expect_identical(version_findings(p, NULL), character())
  git_in(p$home, "rm", "--quiet", "DESCRIPTION")
  empty <- commit_all(p$home)
  commit_all(p$home, list(DESCRIPTION = c("Package: a", "Version: 2026.8.6")))
  expect_identical(version_findings(p, empty), character())
})

test_that("without a commit for base, the default branch of the remote is the base", {
  p <- versioned_package()
  git_in(p$home, "push", "--no-verify", "origin", "main")
  commit_all(p$home, list("R/one.R" = faulty_code))
  for (base in list(NULL, "", strrep("0", 40))) {
    expect_match(version_findings(p, base), "is not higher")
  }
})

test_that("a base that git cannot read is a finding", {
  p <- versioned_package()
  git_in(p$home, "push", "--no-verify", "origin", "main")
  expect_error(version_findings(p, strrep("d", 40)), "Cannot read the commit")
  # The clone does not have this commit, but its remote does.
  other <- commit_all(p$home, list("R/one.R" = faulty_code))
  git_in(p$home, "push", "--no-verify", "origin", "main:other")
  clone <- withr::local_tempdir()
  remote <- git_in(p$home, "remote", "get-url", "origin")$out
  branch <- c("--quiet", "--single-branch", "--branch", "main", "--no-local")
  system2("git", c("clone", branch, shQuote(remote), shQuote(clone)))
  expect_match(version_findings(list(home = clone), other), "is not higher")
})

test_that("a push back to an older commit has a version that is not higher", {
  p <- versioned_package()
  description <- c("Package: fakepkg", "Version: 2026.8.7")
  new <- commit_all(p$home, list(DESCRIPTION = description))
  git_in(p$home, "checkout", "--quiet", p$base)
  expect_match(version_findings(p, new), "Version 2026.8.6 is not higher")
})

test_that("the limit on the date is not for another branch or a merge", {
  local_mocked_bindings(release_day = function() as.Date("2026-08-06"))
  p <- versioned_package()
  git_in(p$home, "push", "--no-verify", "origin", "main")
  git_in(p$home, "checkout", "--quiet", "-b", "develop")
  commit_all(
    p$home,
    list(
      DESCRIPTION = c("Package: fakepkg", "Version: 2026.8.8"),
      "NEWS.md" = "# fakepkg 2026.8.8"
    )
  )
  expect_match(version_findings(p), "further ahead")
  expect_identical(version_findings(p, NULL), character())

  # GitHub checks a pull request on a merge of it into its base.
  git_in(p$home, "checkout", "--quiet", "main")
  git_in(p$home, "merge", "--quiet", "--no-ff", "-m", "A merge", "develop")
  expect_identical(version_findings(p), character())
  commit_all(p$home, list(DESCRIPTION = c("Package: a", "Version: 2026.8.5")))
  git_in(p$home, "merge", "--quiet", "--no-ff", "-m", "A merge", "develop")
  expect_match(version_findings(p), "is not higher")
})
