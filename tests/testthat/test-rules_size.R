test_that("loc_per_file passes a file at the limit and fails one above it", {
  at_limit <- paste0("a", 1:5, " <- 1")
  home <- general_project(list(five.R = at_limit))
  expect_rule_green("loc_per_file", general_findings(home))

  home <- general_project(list(six.R = c(at_limit, "a6 <- 1")))
  found <- general_findings(home)
  expect_rule_red("loc_per_file", found)
  expect_identical(
    rule_lines(found, "loc_per_file"),
    paste(
      "FAIL R/six.R R/six.R: 6 code lines, more than 5.",
      "Fix: split the file into smaller files."
    )
  )
})

test_that("loc_per_file fails a file that R cannot parse", {
  home <- general_project(list(bad.R = "x <- ("))
  found <- general_findings(home)
  expect_identical(
    rule_lines(found, "loc_per_file"),
    paste(
      "FAIL R/bad.R R/bad.R: R cannot parse it.",
      "Fix: correct the syntax of the file."
    )
  )
})

test_that("loc_per_file reads files$code in its order, and gives the PASS detail", {
  rule <- general_rules()$loc_per_file
  home <- general_project(list(
    b.R = paste0("a", 1:6, " <- 1"),
    a.R = paste0("a", 1:7, " <- 1")
  ))
  found <- rule$fn(home, list(code = c("R/b.R", "R/a.R")), limit = 5)
  expect_identical(found$path, c("R/b.R", "R/a.R"))
  expect_identical(
    rule$pass_detail(list(limit = 1000)),
    "no .R file has more than 1000 code lines"
  )
})

test_that("cyclomatic_complexity fails a function above the limit", {
  if_chain <- c(
    "f <- function(x) {",
    "  if (x == 1) {",
    "    1",
    "  } else if (x == 2) {",
    "    2",
    "  } else {",
    "    3",
    "  }",
    "}"
  )
  home <- general_project(list(f.R = if_chain))
  expect_rule_green("cyclomatic_complexity", general_findings(home))

  more <- c(if_chain[1:5], "  } else if (x == 3) {", "    4", if_chain[6:9])
  home <- general_project(list(
    f.R = more,
    g.R = "g <- list(a = function(x) if (x) 1 else if (!x) 2 else 3, b = 1)"
  ))
  write_checkit_yml(
    home,
    c("rules:", "  cyclomatic_complexity:", "    limit: 2")
  )
  found <- general_findings(home)
  expect_rule_red("cyclomatic_complexity", found)
  expect_identical(
    rule_lines(found, "cyclomatic_complexity"),
    paste(
      c(
        "FAIL R/f.R R/f.R: f scores 4 (limit 2).",
        "FAIL R/g.R R/g.R: g$a scores 3 (limit 2)."
      ),
      "Fix: split the function into smaller functions."
    )
  )
})

test_that("loc_per_file and cyclomatic_complexity check the parameter limit", {
  home <- general_project()
  write_checkit_yml(home, c("rules:", "  loc_per_file:", "    limit: 0"))
  expect_error(
    general_findings(home),
    paste0(
      "^checkit.yml: rules: loc_per_file: limit is 0, and it MUST be a ",
      "whole number of 1 or more\\.$"
    )
  )
  write_checkit_yml(
    home,
    c("rules:", "  cyclomatic_complexity:", "    limit: 2.5")
  )
  expect_error(
    general_findings(home),
    paste0(
      "^checkit.yml: rules: cyclomatic_complexity: limit is 2.5, and it ",
      "MUST be a whole number of 1 or more\\.$"
    )
  )
})
