test_that("no_local_assign fails each construct of forbid", {
  home <- general_project(list(
    a.R = c(
      "x <- 1",
      "other::local(1)",
      "delayedAssign(\"y\", 1)",
      "# local(1)",
      "z <- \"x <<- 1\""
    )
  ))
  expect_rule_green("no_local_assign", general_findings(home))

  home <- general_project(list(
    a.R = c("f <- function() {", "  x <<- 1", "  base::assign(\"y\", 2)", "}"),
    b.R = "local(1)"
  ))
  found <- general_findings(home)
  expect_rule_red("no_local_assign", found)
  expect_identical(
    rule_lines(found, "no_local_assign"),
    paste(
      c(
        "FAIL R/a.R R/a.R:2: <<-.",
        "FAIL R/a.R R/a.R:3: assign().",
        "FAIL R/b.R R/b.R:1: local()."
      ),
      "Fix: return the value from a function, and assign it with <- where",
      "it is used."
    )
  )
})

test_that("no_local_assign reads forbid from the config file and checks it", {
  home <- general_project(list(b.R = c("local(1)", "x <<- 1")))
  write_checkit_yml(
    home,
    c("rules:", "  no_local_assign:", "    forbid:", "      - \"<<-\"")
  )
  found <- general_findings(home)
  expect_identical(
    found$detail[found$rule == "no_local_assign"],
    paste(
      "R/b.R:2: <<-. Fix: return the value from a function, and assign it",
      "with <- where it is used."
    )
  )

  write_checkit_yml(
    home,
    c("rules:", "  no_local_assign:", "    forbid:", "      - get()")
  )
  expect_error(
    general_findings(home),
    exact_regexp(paste0(
      "checkit.yml: rules: no_local_assign: forbid holds get(), which is ",
      "not a construct of the rule. The constructs are: local(), assign(), ",
      "delayedAssign(), assignInNamespace(), assignInMyNamespace(), <<-, ->>."
    ))
  )
  write_checkit_yml(home, c("rules:", "  no_local_assign:", "    forbid: []"))
  expect_error(
    general_findings(home),
    exact_regexp(paste(
      "checkit.yml: rules: no_local_assign: forbid is empty. To turn the",
      "rule off, set its level to off."
    ))
  )
})

test_that("no_local_assign gives a PASS detail of the constructs of forbid", {
  pass <- general_rules()$no_local_assign$pass_detail
  expect_identical(
    pass(list(forbid = c("<<-", "local()", "->>", "assign()"))),
    "no .R file calls local or assign, or uses <<- or ->>"
  )
  expect_identical(pass(list(forbid = "<<-")), "no .R file uses <<-")
})
