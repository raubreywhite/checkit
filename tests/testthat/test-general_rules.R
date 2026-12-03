test_that("general_rules() gives the 7 code rules, and each passes a clean project", {
  rules <- general_rules()
  expect_identical(
    names(rules),
    c(
      "loc_per_file",
      "cyclomatic_complexity",
      "comment_share",
      "no_environment_variables",
      "no_local_assign",
      "no_escape_hatches",
      "no_absolute_paths"
    )
  )
  found <- general_findings(general_project())
  expect_identical(found$status, rep("PASS", 7))
  expect_identical(
    found$detail,
    c(
      "no .R file has more than 5 code lines",
      "no function of an .R file has a cyclomatic complexity above 3",
      "no .R file has more than 25% comment lines",
      "no .R file calls Sys.getenv or Sys.setenv",
      "no .R file calls local or assign, or uses <<-",
      paste(
        "no .R file calls suppressWarnings(), suppressMessages(), try(),",
        "tryCatch() or withCallingHandlers()"
      ),
      "no .R file has an absolute path or a file.path() from a string"
    )
  )
})

test_that("texts replaces the PASS detail and the fix of a named rule", {
  rules <- general_rules(list(
    no_environment_variables = list(
      pass_detail = "the own PASS detail",
      fix = function(detail) return(paste("the own fix of", detail))
    ),
    loc_per_file = list(fix = "the own fix")
  ))
  home <- general_project(list(e.R = "Sys.getenv(\"A\")"))
  found <- general_findings(home, rules)
  expect_identical(
    found$detail[found$rule == "no_environment_variables"],
    paste0(
      "R/e.R: Sys.getenv on line 1. Fix: the own fix of R/e.R: ",
      "Sys.getenv on line 1."
    )
  )
  expect_identical(rules$loc_per_file$fix, "the own fix")
  expect_identical(
    rules$no_environment_variables$pass_detail,
    "the own PASS detail"
  )
  expect_identical(
    general_findings(general_project(), rules)$detail[4],
    "the own PASS detail"
  )
  expect_identical(rules$no_absolute_paths$fn, rule_no_absolute_paths)
  expect_identical(
    rules$cyclomatic_complexity$fix,
    "split the function into smaller functions"
  )
})

test_that("texts stops on a name that is not a rule or not a text", {
  expect_error(
    general_rules(list(no_such_rule = list(fix = "x"))),
    "texts names no_such_rule, which is not a general rule.",
    fixed = TRUE
  )
  expect_error(
    general_rules(list(loc_per_file = list(limit = 3))),
    "texts: loc_per_file MUST be a named list of: pass_detail, fix.",
    fixed = TRUE
  )
  expect_error(
    general_rules(list(no_absolute_paths = list(exempt = "x"))),
    paste(
      "texts: no_absolute_paths MUST be a named list of: pass_detail, fix,",
      "exempt_calls."
    ),
    fixed = TRUE
  )
  expect_error(
    general_rules(list("x")),
    "texts MUST be a list named by the names of rules.",
    fixed = TRUE
  )
})
