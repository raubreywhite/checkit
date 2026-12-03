test_that("comment_share warns on a file above the limit and passes one at it", {
  # 1 comment line of 4 lines that are not blank is 25%, the limit. A
  # section marker is not a comment line.
  home <- general_project(list(
    c.R = c("# Part 1 ----", "a <- 1 # one", "b <- 2", "", "d <- 3")
  ))
  expect_rule_green("comment_share", general_findings(home))

  home <- general_project(list(
    c.R = c("a <- 1 # one", "# two", "# Part 1 ----", "b <- 2", "")
  ))
  found <- general_findings(home)
  expect_rule_red("comment_share", found, level = "warn")
  expect_identical(
    rule_lines(found, "comment_share"),
    paste(
      "WARN R/c.R R/c.R: 2 of 4 lines that are not blank are comments,",
      "50%, above the limit of 25%. Fix: move the explanation to README.md",
      "(why) or CHANGELOG.md (what changed)."
    )
  )
})

test_that("comment_share reads files$scripts_sorted and checks its limit", {
  rule <- general_rules()$comment_share
  home <- general_project(list(c.R = "# one"))
  found <- rule$fn(
    home,
    list(code = "R/ok.R", scripts = "R/ok.R", scripts_sorted = "R/c.R"),
    limit = 0.25
  )
  expect_identical(found$path, "R/c.R")
  expect_identical(
    rule$pass_detail(list(limit = 0.25)),
    "no .R file has more than 25% comment lines"
  )
  write_checkit_yml(home, c("rules:", "  comment_share:", "    limit: 2"))
  expect_error(
    general_findings(home),
    paste0(
      "^checkit.yml: rules: comment_share: limit is 2, and it MUST be a ",
      "number from 0 to 1, such as 0\\.25\\.$"
    )
  )
})

test_that("no_environment_variables fails Sys.getenv and Sys.setenv", {
  home <- general_project(list(e.R = "home <- path.expand(\"~\") # Sys.getenv"))
  expect_rule_green("no_environment_variables", general_findings(home))

  home <- general_project(list(
    e.R = c("a <- Sys.getenv(\"A\")", "f <- Sys.setenv"),
    p.R = "x <- ("
  ))
  found <- general_findings(home)
  expect_rule_red("no_environment_variables", found)
  expect_identical(
    rule_lines(found, "no_environment_variables"),
    c(
      paste(
        "FAIL R/e.R R/e.R: Sys.getenv on line 1, Sys.setenv on line 2.",
        "Fix: pass the value as an argument of a function."
      ),
      "FAIL R/p.R R/p.R: R cannot parse it. Fix: correct the syntax of the file."
    )
  )
})

test_that("no_environment_variables reads files$scripts in its order", {
  rule <- general_rules()$no_environment_variables
  home <- general_project(list(
    a.R = "Sys.getenv(\"A\")",
    b.R = "Sys.getenv(\"B\")"
  ))
  found <- rule$fn(home, list(scripts = c("R/b.R", "R/a.R")))
  expect_identical(found$path, c("R/b.R", "R/a.R"))
})

test_that("no_escape_hatches warns on each call of an escape hatch of base", {
  home <- general_project(list(
    t.R = c("other::try(1)", "# try(1)", "x <- \"tryCatch(1)\"")
  ))
  expect_rule_green("no_escape_hatches", general_findings(home))

  home <- general_project(list(
    t.R = c("y <- try(log(1))", "base::suppressWarnings(`tryCatch`(1))")
  ))
  found <- general_findings(home)
  expect_rule_red("no_escape_hatches", found, level = "warn")
  expect_identical(
    rule_lines(found, "no_escape_hatches"),
    paste(
      c(
        "WARN R/t.R R/t.R:1: try().",
        "WARN R/t.R R/t.R:2: suppressWarnings().",
        "WARN R/t.R R/t.R:2: tryCatch()."
      ),
      "Fix: remove the call and let the warning or the error show, or allow",
      "the path in the config file with a reason in a comment."
    )
  )
})
