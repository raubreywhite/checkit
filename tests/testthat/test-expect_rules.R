# The red and green tests of the rules lower_case_names and loc_per_file of
# test_rules(). test-zzz_rule_coverage.R reads their records.

test_that("lower_case_names fails a project with a capital letter in a name and passes one without", {
  p <- local_project()
  expect_rule_green("lower_case_names", run_findings(p))
  writeLines("x <- 1", file.path(p$home, "R", "Bad.R"))
  expect_rule_red("lower_case_names", run_findings(p))
})

test_that("loc_per_file fails a file over the limit and passes one at the limit", {
  p <- local_project()
  write_pbn_yml(p$home, "rules:", "  loc_per_file:", "    limit: 3")
  writeLines(c("a <- 1", "b <- 2", "c <- 3"), file.path(p$home, "R", "ok.R"))
  found <- run_findings(p)
  expect_rule_green("loc_per_file", found)
  writeLines(paste0("x", 1:4, " <- 1"), file.path(p$home, "R", "long.R"))
  found <- run_findings(p)
  expect_identical(
    found$detail[found$rule == "loc_per_file"],
    "R/long.R: 4 lines. Fix: split R/long.R."
  )
  expect_rule_red("loc_per_file", found)
})

findings_of <- function(status, detail = "x", rule = "r") {
  return(data.frame(rule = rule, status = status, path = "p", detail = detail))
}

test_that("expect_rule_red() fails on a PASS, on an allowed finding and on a finding of the other level", {
  expect_success(expect_rule_red("r", findings_of("FAIL")))
  expect_success(expect_rule_red("r", findings_of("WARN"), level = "warn"))
  expect_failure(
    expect_rule_red("r", findings_of("PASS")),
    "^r has no FAIL finding$"
  )
  expect_failure(
    expect_rule_red("r", findings_of("WARN", "x. Fix: y. (allowed)"), "warn"),
    "^r has no WARN finding$"
  )
  expect_failure(expect_rule_red("r", findings_of("WARN")), "no FAIL")
  expect_failure(expect_rule_red("other", findings_of("FAIL")), "other")
})

test_that("expect_rule_green() fails on a WARN or FAIL and on a rule that did not run", {
  expect_success(expect_rule_green("r", findings_of("PASS")))
  expect_failure(
    expect_rule_green("r", findings_of(c("PASS", "WARN"))),
    "^r is not green: its statuses are PASS, WARN$"
  )
  expect_failure(expect_rule_green("r", findings_of("FAIL")), "FAIL$")
  expect_failure(
    expect_rule_green("other", findings_of("PASS")),
    "^other is not green: its statuses are $"
  )
})

test_that("expect_rules_covered() fails and names a rule with only a green record", {
  r <- rule(function(path, files) return(no_findings()), "pass", "fix")
  expect_rule_green("covered_only_green", findings_of("PASS", rule = "covered_only_green"))
  expect_failure(
    expect_rule_green("covered_only_green", findings_of("FAIL"))
  )
  expect_failure(
    expect_rules_covered(list(covered_only_green = r)),
    "^No expect_rule_red\\(\\) for: covered_only_green$"
  )
  expect_failure(expect_rule_red("covered_only_red", findings_of("PASS")))
  expect_failure(
    expect_rules_covered(list(covered_only_red = r, covered_none = r)),
    paste0(
      "^No expect_rule_red\\(\\) for: covered_none\n",
      "No expect_rule_green\\(\\) for: covered_only_red, covered_none$"
    )
  )
  expect_rule_red("covered_only_green", findings_of("FAIL", rule = "covered_only_green"))
  expect_success(expect_rules_covered(list(covered_only_green = r)))
  expect_error(expect_rules_covered(list(r)), "A registry MUST")
})
