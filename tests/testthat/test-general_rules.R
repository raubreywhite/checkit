test_that("general_rules() gives the 12 rules, and each code rule passes a clean project", {
  rules <- general_rules()
  expect_identical(
    names(rules),
    c(
      "rule_set_pinned",
      "lower_case_names",
      "frozen_versions_unchanged",
      "changelog_with_code",
      "gitexclude_not_tracked",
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
    "texts: loc_per_file MUST be a named list of: pass_detail, fix, locked_reason.",
    fixed = TRUE
  )
  expect_error(
    general_rules(list(no_absolute_paths = list(exempt = "x"))),
    paste(
      "texts: no_absolute_paths MUST be a named list of: pass_detail, fix,",
      "locked_reason, exempt_calls."
    ),
    fixed = TRUE
  )
  expect_error(
    general_rules(list("x")),
    "texts MUST be a list named by the names of rules.",
    fixed = TRUE
  )
})

test_that("check_folder() on a project of checkit_2026_12_22 prints each of the 12 rules", {
  home <- withr::local_tempdir()
  writeLines("extends: checkit_2026_12_22", file.path(home, "checkit.yml"))
  dir.create(file.path(home, "R"))
  writeLines("x <- 1", file.path(home, "R", "ok.R"))
  writeLines("Sys.getenv(\"A\")", file.path(home, "R", "Env.R"))
  quit_status <- NULL
  local_mocked_bindings(quit_r = function(status) {
    quit_status <<- status
    return(invisible(NULL))
  })
  out <- utils::capture.output(found <- check_folder(home))
  rules <- names(general_rules())
  expect_identical(unique(found$rule), rules)
  expect_identical(length(rules), 12L)
  for (r in rules) {
    expect_true(
      any(grepl(paste0("^(PASS|WARN|FAIL)  ", r, "  "), out)),
      label = r
    )
  }
  expect_identical(
    out[1],
    "Rules: checkit_2026_12_22, 0 overrides, 0 allowed paths (checkit.yml)"
  )
  expect_identical(
    found$status[
      found$rule %in% c("lower_case_names", "no_environment_variables")
    ],
    c("FAIL", "FAIL")
  )
  expect_identical(
    found$status[found$rule == "rule_set_pinned"],
    "PASS"
  )
  expect_identical(utils::tail(out, 1), "10 PASS, 0 WARN, 2 FAIL, 0 OFF")
  expect_identical(quit_status, if (interactive()) NULL else 1)
})

test_that("checkit has one rule set, checkit_2026_12_22, with each rule and an empty except", {
  sets <- system.file("rules", package = "checkit")
  expect_identical(list.files(sets), "checkit_2026_12_22.yml")
  set <- yaml::read_yaml(file.path(sets, "checkit_2026_12_22.yml"))
  expect_identical(set$loc_per_file$except, list())
  expect_setequal(names(set), c("packages", names(general_rules())))
  expect_identical(set$packages, list(checkit = "2026.12.22"))
  home <- withr::local_tempdir()
  writeLines("extends: checkit_2026_12_03", file.path(home, "checkit.yml"))
  expect_error(
    folder_findings(home),
    "The sets are: checkit_2026_12_22.",
    fixed = TRUE
  )
})
