test_that("rule_set_pinned fails a package that is not installed", {
  p <- file_project(set_with_packages("{checkitnosuchpackage: 1.0.0}"))
  found <- file_findings(p)
  expect_rule_red("rule_set_pinned", found)
  expect_identical(
    rule_lines(found, "rule_set_pinned"),
    paste(
      "FAIL  checkitnosuchpackage: not installed, and the rule set",
      "checkit_2026_01_01 needs checkitnosuchpackage 1.0.0 or newer.",
      "Fix: install the package at the version that the rule set names, or",
      "newer."
    )
  )
})

test_that("rule_set_pinned fails a package older than its minimum", {
  installed <- as.character(utils::packageVersion("stats"))
  p <- file_project(set_with_packages("{stats: 999.0.0}"))
  found <- file_findings(p)
  expect_rule_red("rule_set_pinned", found)
  expect_identical(
    rule_lines(found, "rule_set_pinned"),
    paste0(
      "FAIL  stats: version ",
      installed,
      " is installed, and the rule set checkit_2026_01_01 needs 999.0.0 or ",
      "newer. Fix: install the package at the version that the rule set ",
      "names, or newer."
    )
  )
})

test_that("rule_set_pinned passes a package at its minimum and above it", {
  installed <- as.character(utils::packageVersion("stats"))
  p <- file_project(set_with_packages(paste0("{stats: ", installed, "}")))
  found <- file_findings(p)
  expect_rule_green("rule_set_pinned", found)
  expect_identical(
    rule_lines(found, "rule_set_pinned"),
    paste(
      "PASS  each package of the rule set is installed at its minimum",
      "version or newer"
    )
  )
  p <- file_project(set_with_packages("{stats: 0.0.1, utils: 1.0}"))
  expect_rule_green("rule_set_pinned", file_findings(p))
})

test_that("rule_set_pinned gives one FAIL for each package, in the order of the key", {
  p <- file_project(set_with_packages(
    "{zzznosuchpackage: 1.0, stats: 0.0.1, aaanosuchpackage: 2.0}"
  ))
  found <- file_findings(p)
  rows <- found[found$rule == "rule_set_pinned", ]
  expect_identical(rows$status, c("FAIL", "FAIL"))
  expect_identical(rows$path, c("", ""))
  expect_identical(
    sub(":.*$", "", rows$detail),
    c("zzznosuchpackage", "aaanosuchpackage")
  )
})

test_that("rule_set_pinned passes a set without the key packages", {
  p <- file_project(file_set[-1])
  expect_identical(
    file_findings(p)$status[file_findings(p)$rule == "rule_set_pinned"],
    "PASS"
  )
})

test_that("rule_set_pinned stops on a key packages that is not a map of versions", {
  p <- file_project(set_with_packages("[stats]"))
  expect_error(
    file_findings(p),
    paste(
      "The key packages of the rule set checkit_2026_01_01 MUST map the name",
      "of each package to one version, such as checkit: 2026.12.3."
    ),
    fixed = TRUE
  )
  p <- file_project(set_with_packages("{stats: not a version}"))
  expect_error(file_findings(p), "MUST map the name", fixed = TRUE)
})
