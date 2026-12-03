pass_fn <- function(path, files) return(no_findings())

test_that("compose_rules() replaces an entry by name: the later registry wins, and the result holds the name once", {
  r1 <- rule(pass_fn, "first", "fix")
  r2 <- rule(pass_fn, "second", "fix")
  out <- compose_rules(list(a = r1), list(a = r2))
  expect_identical(out[["a"]], r2)
  expect_identical(sum(names(out) == "a"), 1L)
  # c() keeps both, and [[ returns the first.
  expect_identical(c(list(a = r1), list(a = r2))[["a"]], r1)
})

test_that("compose_rules() keeps the order of first appearance", {
  r <- rule(pass_fn, "x", "fix")
  out <- compose_rules(list(a = r, b = r), list(c = r, a = r), list(b = r))
  expect_identical(names(out), c("a", "b", "c"))
  expect_identical(compose_rules(), list())
})

test_that("compose_rules() stops on an entry that is not a rule or a registry without names", {
  r <- rule(pass_fn, "x", "fix")
  expect_error(
    compose_rules(list(a = r, b = list())),
    "The entry b of the registry is not a rule. Make it with checkit::rule().",
    fixed = TRUE
  )
  expect_error(
    compose_rules(list(r)),
    "A registry MUST be a list of rules with one name for each rule.",
    fixed = TRUE
  )
})

test_that("rule() keeps its arguments and stops on a wrong type", {
  r <- rule(pass_fn, "x", function(d) return(d), locked_reason = "Why.")
  expect_s3_class(r, "checkit_rule")
  expect_identical(
    names(r),
    c("fn", "pass_detail", "fix", "check_params", "locked_reason")
  )
  expect_null(r$check_params)
  expect_error(rule("f", "x", "y"), "fn MUST be a function.", fixed = TRUE)
  expect_error(rule(pass_fn, 1, "y"), "pass_detail MUST be", fixed = TRUE)
  expect_error(rule(pass_fn, "x", NULL), "fix MUST be", fixed = TRUE)
})
