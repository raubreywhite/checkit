# The red and green test helpers. Each rule of a registry needs a test
# project that makes it fail and a test project that makes it pass.
# expect_rule_red() and expect_rule_green() assert a direction on findings
# and record the rule in rule_records. expect_rules_covered() reads the
# records. testthat runs every test file of a package in one R session, so
# a test file that runs last sees the records of all the files before it.
rule_records <- new.env(parent = emptyenv())
rule_records$red <- character(0)
rule_records$green <- character(0)

#' Test that a rule fails or passes
#'
#' `expect_rule_red()` is a testthat expectation: `found` has a finding of
#' `rule` with the status of `level` that the key `allow` does not cover.
#' `expect_rule_green()`
#' is the opposite: `found` has a PASS line of `rule`, so the rule ran, and
#' no WARN or FAIL finding of `rule`.
#'
#' Each call records `rule` as red or green, whether the expectation passes
#' or fails. [expect_rules_covered()] reads these records. An allowed finding
#' has `" (allowed)"` in its detail, and `expect_rule_red()` does not count
#' it. The helpers need the package testthat.
#'
#' @param rule The name of the rule.
#' @param found The findings, as [folder_findings()] gives them.
#' @param level The level of the rule in the rule set of the test project,
#'   `"fail"` or `"warn"`. `expect_rule_red()` looks for a finding with this
#'   status.
#' @return `found`, invisibly.
#' @examples
#' found <- data.frame(
#'   rule = "no_capitals",
#'   status = "FAIL",
#'   path = "Notes.txt",
#'   detail = "Notes.txt: a capital letter in the name. Fix: rename it."
#' )
#' if (requireNamespace("testthat", quietly = TRUE)) {
#'   checkit::expect_rule_red("no_capitals", found)
#' }
#' @family test helpers
#' @export
expect_rule_red <- function(rule, found, level = "fail") {
  need_testthat()
  status <- toupper(match.arg(level, c("fail", "warn")))
  open <- found$rule == rule &
    found$status == status &
    !grepl(" (allowed)", found$detail, fixed = TRUE)
  testthat::expect(
    any(open),
    paste0(rule, " has no ", status, " finding")
  )
  rule_records$red <- union(rule_records$red, rule)
  return(invisible(found))
}

#' @rdname expect_rule_red
#' @export
expect_rule_green <- function(rule, found) {
  need_testthat()
  rows <- found$status[found$rule == rule]
  testthat::expect(
    any(rows == "PASS") && !any(rows %in% c("WARN", "FAIL")),
    paste0(
      rule,
      " is not green: its statuses are ",
      paste(rows, collapse = ", ")
    )
  )
  rule_records$green <- union(rule_records$green, rule)
  return(invisible(found))
}

#' Test that each rule of a registry has a red and a green test
#'
#' `expect_rules_covered()` is one testthat expectation. It fails when a rule
#' of the registry `rules` has no record of [expect_rule_red()] or no record
#' of [expect_rule_green()] in this R session. The failure message names each
#' of these rules.
#'
#' Call it in the test file whose name sorts last, such as
#' `test-zzz_rule_coverage.R`. testthat runs the test files in the order of
#' their names, in one R session, so that file sees the records of all the
#' others.
#'
#' @param rules The registry: a named list of [rule()] entries.
#' @return The names of the rules, invisibly.
#' @examples
#' # In tests/testthat/test-zzz_rule_coverage.R of a package:
#' # test_that("each rule has a red and a green test", {
#' #   checkit::expect_rules_covered(my_rules())
#' # })
#' @family test helpers
#' @export
expect_rules_covered <- function(rules) {
  need_testthat()
  check_registry(rules)
  no_red <- setdiff(names(rules), rule_records$red)
  no_green <- setdiff(names(rules), rule_records$green)
  testthat::expect(
    length(no_red) == 0 && length(no_green) == 0,
    paste(
      c(
        if (length(no_red) > 0) {
          paste("No expect_rule_red() for:", paste(no_red, collapse = ", "))
        },
        if (length(no_green) > 0) {
          paste(
            "No expect_rule_green() for:",
            paste(no_green, collapse = ", ")
          )
        }
      ),
      collapse = "\n"
    )
  )
  return(invisible(names(rules)))
}

# Stops when the package testthat is not installed.
need_testthat <- function() {
  if (!requireNamespace("testthat", quietly = TRUE)) {
    stop(
      "The test helpers of checkit need the package testthat.",
      call. = FALSE
    )
  }
  return(invisible(TRUE))
}
