test_that("no_absolute_paths fails an absolute path and a file.path() from a string", {
  home <- general_project(list(
    p.R = c(
      "a <- \"data/x.csv\"",
      "b <- \"/\"",
      "d <- file.path(root, \"x.csv\")",
      "e <- \"https://example.org/a/b\"",
      "# \"/home/a/x.csv\""
    )
  ))
  expect_rule_green("no_absolute_paths", general_findings(home))

  home <- general_project(list(
    p.R = c(
      "a <- \"/home/a/x.csv\"",
      "b <- file.path(\"data\", \"x.csv\")",
      "d <- c(\"C:/data\", \"~/x\")",
      "e <- fs::path(\"out\", \"y\")"
    )
  ))
  found <- general_findings(home)
  expect_rule_red("no_absolute_paths", found)
  fix <- paste(
    "Fix: build each path from a folder that an argument of a function",
    "gives."
  )
  expect_identical(
    rule_lines(found, "no_absolute_paths"),
    paste(
      c(
        "FAIL R/p.R R/p.R:1: \"/home/a/x.csv\".",
        "FAIL R/p.R R/p.R:2: file.path(\"data\", ...).",
        "FAIL R/p.R R/p.R:3: \"C:/data\".",
        "FAIL R/p.R R/p.R:3: \"~/x\".",
        "FAIL R/p.R R/p.R:4: fs::path(\"out\", ...)."
      ),
      fix
    )
  )
})

test_that("no_absolute_paths exempts the arguments of the calls of exempt_calls", {
  lines <- c(
    "pkgx::setup(home = \"/home/a/\", data = file.path(\"data\", \"x\"))",
    "setup(home = \"/home/b/\")",
    "pkgy::setup(home = \"/home/c/\")"
  )
  home <- general_project(list(s.R = lines))
  found <- general_findings(home)
  expect_identical(
    sub("\\. Fix: .*$", "", found$detail[found$rule == "no_absolute_paths"]),
    c(
      "R/s.R:1: \"/home/a/\"",
      "R/s.R:1: file.path(\"data\", ...)",
      "R/s.R:2: \"/home/b/\"",
      "R/s.R:3: \"/home/c/\""
    )
  )

  rules <- general_rules(list(
    no_absolute_paths = list(exempt_calls = c(pkgx = "setup"))
  ))
  found <- general_findings(home, rules)
  expect_identical(
    sub("\\. Fix: .*$", "", found$detail[found$rule == "no_absolute_paths"]),
    c("R/s.R:2: \"/home/b/\"", "R/s.R:3: \"/home/c/\"")
  )

  writeLines(lines[1], file.path(home, "R", "s.R"))
  expect_rule_green("no_absolute_paths", general_findings(home, rules))
})

test_that("no_absolute_paths stops on exempt_calls without a package name", {
  rules <- general_rules(list(
    no_absolute_paths = list(exempt_calls = "setup")
  ))
  home <- general_project()
  expect_error(
    general_findings(home, rules),
    paste(
      "exempt_calls MUST be a character vector of functions, each named by",
      "its package, such as c(utils = \"read.csv\")."
    ),
    fixed = TRUE
  )
})
