test_that("rules() returns the columns rule, level, needs, fix and parameters, with the changes of the config file", {
  p <- local_project()
  write_pbn_yml(
    p$home,
    "rules:",
    "  loc_per_file:",
    "    limit: 500",
    "  unknown_path: off"
  )
  args <- pbn_args(p)
  args$scope <- NULL
  names(args)[names(args) == "path"] <- "home"
  printed <- utils::capture.output(table <- do.call(rules, args))
  forbid <- c(
    "local()",
    "assign()",
    "delayedAssign()",
    "assignInNamespace()",
    "assignInMyNamespace()",
    "<<-",
    "->>"
  )
  expected <- data.frame(
    rule = c(
      "lower_case_names",
      "results_contract",
      "gitexclude_not_tracked",
      "loc_per_file",
      "cyclomatic_complexity",
      "no_local_assign",
      "r_parses",
      "unknown_path"
    ),
    level = c("fail", "fail", "fail", "fail", "fail", "fail", "fail", "off"),
    needs = c(
      "no capital letter in a name",
      "every results file passes",
      "no path with gitexclude in its name",
      "no .R file has more than 500 lines",
      "no function scores above 15",
      paste("no .R file uses", paste(forbid, collapse = " ")),
      "R parses every .R file",
      "the layout names each top-level path"
    ),
    fix = c(
      "rename it in lower case",
      "fix the results",
      "remove it from git",
      "split ",
      "split the function",
      "assign at the line of the object",
      "never this fix",
      "move it"
    ),
    parameters = c(
      "",
      "",
      "",
      "limit: 500",
      "limit: 15",
      paste("forbid:", paste(forbid, collapse = ", ")),
      "",
      ""
    )
  )
  expect_identical(table, expected)
  expect_identical(
    printed[1:9],
    c(
      "Rules: house_2026_11_17, 2 overrides, 0 allowed paths (pbn.yml)",
      "",
      "lower_case_names (FAIL)",
      "  needs: no capital letter in a name",
      "  fix: rename it in lower case",
      "",
      "results_contract (FAIL)",
      "  needs: every results file passes",
      "  fix: fix the results"
    )
  )
  expect_identical(
    printed[15:19],
    c(
      "loc_per_file (FAIL)",
      "  needs: no .R file has more than 500 lines",
      "  parameters: limit: 500",
      "  fix: split ",
      ""
    )
  )
})

test_that("rules() gives zero rows for a registry with no rule of the set", {
  p <- local_project()
  printed <- utils::capture.output(
    table <- rules(
      p$home,
      config = "pbn.yml",
      rules = test_rules()["in_no_set"],
      sets = p$sets,
      messages = pbn_messages,
      set_pattern = house_pattern
    )
  )
  expect_identical(
    printed,
    "Rules: house_2026_11_17, 0 overrides, 0 allowed paths (pbn.yml)"
  )
  expect_identical(
    names(table),
    c("rule", "level", "needs", "fix", "parameters")
  )
  expect_identical(nrow(table), 0L)
})

test_that("rules() stops on a folder that does not exist", {
  expect_error(
    rules(
      file.path(tempdir(), "no_such_folder_checkit"),
      rules = test_rules(),
      messages = pbn_messages
    ),
    "The project folder does not exist"
  )
})
