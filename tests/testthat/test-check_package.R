test_that("a package without a fault has no finding and does not quit R", {
  quits <- numeric(0)
  local_mocked_bindings(
    quit_r = function(status) quits <<- c(quits, status),
    check_pkgdown_config = function() return(character())
  )
  out <- capture.output(found <- check_package(fake_package()))
  expect_identical(nrow(found), 0L)
  expect_identical(names(found), c("check", "finding"))
  expect_identical(sum(out == "PASS"), 6L)
  expect_identical(quits, numeric(0))
})

test_that("an error in one check is a finding, hides no other finding and quits R with status 1", {
  quits <- numeric(0)
  local_mocked_bindings(
    quit_r = function(status) quits <<- c(quits, status),
    check_words = function(entries) stop("no words today"),
    check_pkgdown_config = function() return("a wrong entry")
  )
  home <- fake_package(list("R/long.R" = lines_of_code(6)))
  out <- capture.output(found <- check_package(home, max_loc = 5))
  expect_identical(
    found$check,
    c("Code lines", "Words", "pkgdown configuration")
  )
  expect_match(found$finding[2], "no words today")
  for (text in found$finding) {
    expect_true(any(grepl(text, out, fixed = TRUE)))
  }
  expect_identical(quits, if (interactive()) numeric(0) else 1)
})

test_that("the code files are those that R collates", {
  home <- fake_package(list(
    "R/a.r" = "",
    "R/b.S" = "",
    "R/c.s" = "",
    "R/d.q" = "",
    "R/unix/e.R" = "",
    "R/windows/f.R" = "",
    "R/helpers/g.R" = "",
    "R/notes.txt" = ""
  ))
  withr::local_dir(home)
  expect_setequal(
    package_code_files(),
    paste0(
      "R/",
      c("a.r", "b.S", "c.s", "d.q", "one.R", "unix/e.R", "windows/f.R")
    )
  )
})

test_that("a package without a code file has a finding", {
  home <- fake_package()
  unlink(file.path(home, "R/one.R"))
  found <- package_findings(home)
  expect_match(found[1], "^Code files: Found no code file")
  expect_true("Code lines: There is no code file to check." %in% found)
  expect_true("Lint: There is no code file to check." %in% found)
})

test_that("a file above the limit is a finding, and one at the limit is not", {
  home <- fake_package(list(
    "R/at.R" = lines_of_code(5),
    "R/over.r" = lines_of_code(6)
  ))
  expect_identical(
    package_findings(home, max_loc = 5),
    paste(
      "Code lines: R/over.r: 6 code lines, and the limit is 5.",
      "Split it, or add it to loc_allowlist."
    )
  )
  expect_identical(
    package_findings(home, max_loc = 5, loc_allowlist = "R/over.r"),
    character()
  )
})

test_that("an entry of loc_allowlist that names no code file is a finding", {
  expect_identical(
    package_findings(fake_package(), loc_allowlist = "R/one.R\nR/gone.R\n"),
    "Code lines: loc_allowlist: R/gone.R names no code file. Remove it."
  )
})

test_that("a file that R cannot parse does not hide the next file", {
  home <- fake_package(list(
    "R/a_bad.R" = "f <- function( {",
    "R/b_long.R" = lines_of_code(6)
  ))
  found <- package_findings(home, max_loc = 5)
  lines <- grep("^Code lines", found, value = TRUE)
  expect_length(lines, 2)
  expect_match(lines[1], "R/a_bad.R, because R cannot parse it")
  expect_match(lines[2], "R/b_long.R: 6 code lines")
})

test_that("a long article and a long table cell are findings", {
  words <- function(n) return(paste(rep("word", n), collapse = " "))
  home <- fake_package(list(
    "vignettes/at.Rmd" = words(2500),
    "vignettes/over.Rmd" = words(2501),
    "vignettes/_child.Rmd" = words(2501),
    "vignettes/articles/cell.qmd" = c(
      "| a | b |",
      "|---|---|",
      paste("|", words(30), "|", words(31), "|")
    )
  ))
  expect_setequal(
    package_findings(home),
    c(
      "Words: vignettes/over.Rmd: 2501 words, and the limit is 2500",
      paste(
        "Words: vignettes/articles/cell.qmd: a table cell of 31 words, and",
        "the limit is 30. It starts with:",
        words(10)
      )
    )
  )
})

test_that("word_limits checks its files, and a wrong entry is a finding", {
  home <- fake_package(list(
    "vignettes/a.Rmd" = "word",
    "inst/t.md" = "one two three",
    "inst/u.md" = "one two three"
  ))
  expect_identical(
    package_findings(home, word_limits = "inst/t.md: 3"),
    character()
  )
  found <- package_findings(
    home,
    word_limits = c(
      "inst/t.md: 2",
      "inst/t.md: 9",
      "vignettes/a.Rmd: 5",
      "inst/gone.md: 5",
      "inst/u.md five"
    )
  )
  expect_identical(
    found,
    paste0(
      "Words: ",
      c(
        "word_limits: \"inst/t.md: 9\" names a file that has an entry already",
        paste(
          "word_limits: \"vignettes/a.Rmd: 5\" names an article,",
          "and the limits of an article are fixed"
        ),
        "word_limits: \"inst/gone.md: 5\" names no file",
        "word_limits: \"inst/u.md five\" is not <path>: <words> with a whole number",
        "inst/t.md: 3 words, and the limit is 2"
      )
    )
  )
})

seq_fault <- c("two <- function(x) {", "  return(1:length(x))", "}")

test_that("a lint is a finding, unless lint_allowlist names it", {
  home <- fake_package(list(
    "R/two.R" = seq_fault,
    # A .lintr file has no effect.
    ".lintr" = "exclusions: list(\"R/two.R\")"
  ))
  expect_match(package_findings(home), "^Lint: R/two.R:2  seq_linter  ")
  expect_identical(
    package_findings(home, lint_allowlist = "R/two.R:seq_linter"),
    character()
  )
})

test_that("each wrong entry of lint_allowlist is a finding, and hides no lint", {
  home <- fake_package(list("R/two.R" = seq_fault))
  found <- package_findings(
    home,
    lint_allowlist = c("R/one.R", "R/gone.R:seq_linter", "R/one.R:seq_linter")
  )
  expect_identical(
    found[1:3],
    paste(
      "Lint: lint_allowlist:",
      c(
        "R/one.R is not <path>:<linter>.",
        "R/gone.R:seq_linter names no code file. Remove it.",
        "R/one.R:seq_linter accepts no lint. Remove it."
      )
    )
  )
  expect_length(found, 4)
  expect_match(found[4], "R/two.R:2  seq_linter")
})

test_that("the complexity of an R6 class is that of each method", {
  r6 <- function(...) {
    methods <- vapply(
      list(...),
      function(n) return(paste(branches(n), collapse = "\n")),
      character(1)
    )
    methods <- paste0("m", seq_along(methods), " = ", methods)
    return(c(
      "K <- R6::R6Class(",
      "  public = list(",
      paste(methods, collapse = ",\n"),
      "  )",
      ")"
    ))
  }
  expect_identical(
    package_findings(fake_package(list("R/k.R" = r6(9, 9, 9)))),
    character()
  )
  found <- package_findings(fake_package(list("R/k.R" = r6(1, 20))))
  expect_length(found, 1)
  expect_match(
    found,
    "R/k.R:7  cyclocomp_linter  .* complexity of method m2\\(\\) from "
  )
})

test_that("a complex function is a finding, and max_cyclocomp is the limit", {
  code <- branches(20)
  code[1] <- paste("two <-", code[1])
  home <- fake_package(list("R/two.R" = code))
  expect_match(package_findings(home), "R/two.R:1  cyclocomp_linter")
  expect_identical(package_findings(home, max_cyclocomp = 50), character())
})

test_that("a function that the package must not call is a finding", {
  home <- fake_package(list(
    "R/two.R" = c(
      "two <- function(x) {",
      "  x <- collect(x)",
      "  return(sapply(x, abs))",
      "}"
    )
  ))
  expect_match(package_findings(home), "R/two.R:3  undesirable_function")
  found <- package_findings(
    home,
    undesirable_functions = c("collect: use take()", "sapply: fine", "wrong")
  )
  expect_identical(
    found[1:2],
    paste(
      "Lint: undesirable_functions:",
      c(
        "sapply: fine names a function that is in the list already.",
        "wrong is not <function>: <what to use instead>."
      )
    )
  )
  expect_length(found, 4)
  expect_match(found[3], "R/two.R:2  .*use take\\(\\)")
})

test_that("only a block of 5 or more lines of commented code is a finding", {
  code <- paste0("# a", 1:5, " <- ", 1:5)
  short <- fake_package(list("R/two.R" = code[1:4]))
  expect_identical(package_findings(short), character())
  long <- package_findings(fake_package(list("R/two.R" = code)))
  expect_length(long, 1)
  expect_match(long, "R/two.R:1  commented_code_linter")
})

test_that("code after return() is a finding, and stop() in switch() is not", {
  home <- fake_package(list(
    "R/two.R" = c(
      "two <- function(x) {",
      "  x <- switch(x, a = 1, stop(\"no\", call. = FALSE))",
      "  return(x)",
      "  x <- 2",
      "}"
    )
  ))
  found <- package_findings(home)
  expect_true(any(grepl("R/two.R:4  unreachable_linter", found)))
  expect_false(any(grepl("R/two.R:2 ", found)))
})

test_that("another version of lintr or cyclocomp is a finding", {
  expect_match(
    package_findings(fake_package(), lintr_version = "0.0.1"),
    "^Lint: The lint check needs lintr 0.0.1 and cyclocomp 1.1.2. This"
  )
  expect_error(check_versions(c(no.such.package = "1")), "not installed")
})

test_that("a documented function that does not exist is a finding", {
  home <- fake_package(list(
    "README.md" = c("Use `fakepkg::one()`.", "Or fakepkg::gone."),
    "vignettes/a.Rmd" = "See `org::path()`, `org::lost()` and `fakepkg::d`.",
    "data/d.rda" = "",
    "NEWS.md" = "Removed: `fakepkg::old()`."
  ))
  real <- public_names
  local_mocked_bindings(public_names = function(package, own) {
    if (package == "org") {
      return("path")
    }
    return(real(package, own))
  })
  expect_identical(
    package_findings(home),
    paste(
      "Documented functions:",
      c(
        "README.md:2  fakepkg::gone does not exist, or is not exported.",
        "vignettes/a.Rmd:1  org::lost does not exist, or is not exported."
      )
    )
  )
})

test_that("a sibling package that git cannot read is a finding", {
  local_mocked_bindings(
    clone_sibling = function(repository, dir) {
      stop("Could not read ", repository)
    }
  )
  home <- fake_package(list("README.md" = "`org::path()`, `fakepkg::gone()`"))
  found <- package_findings(home)
  expect_length(found, 2)
  expect_match(found[1], "Could not read raubreywhite/org")
  expect_match(found[2], "fakepkg::gone")
})

test_that("a wrong entry in _pkgdown.yml is a finding", {
  # The installed pkgdown, because R CMD check has no mirror with binaries.
  skip_if_not_installed("pkgdown")
  local_mocked_bindings(install_pkgdown = function(website, lib) return(lib))
  reference <- function(name) {
    return(c(
      "url: https://example.com/fakepkg",
      "reference:",
      "- contents:",
      paste("  -", name)
    ))
  }
  home <- fake_package(list(
    "man/one.Rd" = c("\\name{one}", "\\alias{one}", "\\title{One}"),
    "_pkgdown.yml" = reference("gone")
  ))
  withr::local_dir(home)
  expect_match(check_pkgdown_config(), "gone.* must be a known topic")
  writeLines(reference("one"), "_pkgdown.yml")
  expect_identical(check_pkgdown_config(), character())
})
