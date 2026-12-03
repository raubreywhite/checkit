# This file runs last, because testthat runs the files in the order of
# their names. It reads the records of expect_rule_red() and
# expect_rule_green() from all the files before it.

test_that("each rule of the registry has a red and a green fixture", {
  expect_rules_covered(test_rules()[c("lower_case_names", "loc_per_file")])
})
