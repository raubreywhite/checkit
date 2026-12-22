test_that("loc_per_file passes a file at the limit and fails one above it", {
  at_limit <- paste0("a", 1:5, " <- 1")
  home <- general_project(list(five.R = at_limit))
  expect_rule_green("loc_per_file", general_findings(home))

  home <- general_project(list(six.R = c(at_limit, "a6 <- 1")))
  found <- general_findings(home)
  expect_rule_red("loc_per_file", found)
  expect_identical(
    rule_lines(found, "loc_per_file"),
    paste(
      "FAIL R/six.R R/six.R: 6 code lines, more than 5.",
      "Fix: split the file into smaller files."
    )
  )
})

test_that("loc_per_file fails a file that R cannot parse", {
  home <- general_project(list(bad.R = "x <- ("))
  found <- general_findings(home)
  expect_identical(
    rule_lines(found, "loc_per_file"),
    paste(
      "FAIL R/bad.R R/bad.R: R cannot parse it.",
      "Fix: correct the syntax of the file."
    )
  )
})

test_that("loc_per_file reads files$code in its order, and gives the PASS detail", {
  rule <- general_rules()$loc_per_file
  home <- general_project(list(
    b.R = paste0("a", 1:6, " <- 1"),
    a.R = paste0("a", 1:7, " <- 1")
  ))
  found <- rule$fn(home, list(code = c("R/b.R", "R/a.R")), limit = 5)
  expect_identical(found$path, c("R/b.R", "R/a.R"))
  expect_identical(
    rule$pass_detail(list(limit = 1000)),
    "no .R file has more than 1000 code lines"
  )
})

test_that("cyclomatic_complexity fails a function above the limit", {
  if_chain <- c(
    "f <- function(x) {",
    "  if (x == 1) {",
    "    1",
    "  } else if (x == 2) {",
    "    2",
    "  } else {",
    "    3",
    "  }",
    "}"
  )
  home <- general_project(list(f.R = if_chain))
  expect_rule_green("cyclomatic_complexity", general_findings(home))

  more <- c(if_chain[1:5], "  } else if (x == 3) {", "    4", if_chain[6:9])
  home <- general_project(list(
    f.R = more,
    g.R = "g <- list(a = function(x) if (x) 1 else if (!x) 2 else 3, b = 1)"
  ))
  write_checkit_yml(
    home,
    c("rules:", "  cyclomatic_complexity:", "    limit: 2")
  )
  found <- general_findings(home)
  expect_rule_red("cyclomatic_complexity", found)
  expect_identical(
    rule_lines(found, "cyclomatic_complexity"),
    paste(
      c(
        "FAIL R/f.R R/f.R: f scores 4 (limit 2).",
        "FAIL R/g.R R/g.R: g$a scores 3 (limit 2)."
      ),
      "Fix: split the function into smaller functions."
    )
  )
})

test_that("loc_per_file and cyclomatic_complexity check the parameter limit", {
  home <- general_project()
  write_checkit_yml(home, c("rules:", "  loc_per_file:", "    limit: 0"))
  expect_error(
    general_findings(home),
    paste0(
      "^checkit.yml: rules: loc_per_file: limit is 0, and it MUST be a ",
      "whole number of 1 or more\\.$"
    )
  )
  write_checkit_yml(
    home,
    c("rules:", "  cyclomatic_complexity:", "    limit: 2.5")
  )
  expect_error(
    general_findings(home),
    paste0(
      "^checkit.yml: rules: cyclomatic_complexity: limit is 2.5, and it ",
      "MUST be a whole number of 1 or more\\.$"
    )
  )
})

test_that("loc_per_file passes a longer file that except names, and no other file", {
  long <- paste0("a", 1:6, " <- 1")
  home <- general_project(list(six.R = long, seven.R = c(long, "a7 <- 1")))
  # The set gives except, as a rule set of a project does.
  sets <- file.path(home, "sets", "checkit_2026_01_01.yml")
  writeLines(sub("^  limit: 5$", "  limit: 5\n  except: []", general_set), sets)
  failed <- function(lines = character(0)) {
    write_checkit_yml(home, lines)
    found <- general_findings(home)
    return(found$path[found$rule == "loc_per_file" & found$status == "FAIL"])
  }
  expect_setequal(failed(), c("R/six.R", "R/seven.R"))
  except <- function(value) {
    return(c("rules:", "  loc_per_file:", paste0("    except: ", value)))
  }
  expect_identical(failed(except("[R/six.R]")), "R/seven.R")
  # Only the whole path counts.
  expect_setequal(failed(except("[six.R, R]")), c("R/six.R", "R/seven.R"))
  expect_identical(failed(except("[R/six.R, R/seven.R]")), character(0))
  expect_rule_green("loc_per_file", general_findings(home))
  expect_identical(
    rule_lines(general_findings(home), "loc_per_file"),
    "PASS  no .R file has more than 5 code lines, other than R/six.R, R/seven.R"
  )
})

test_that("loc_per_file fails a file of except that R cannot parse", {
  home <- general_project(list(bad.R = "x <- ("))
  found <- general_rules()$loc_per_file$fn(
    home,
    list(code = "R/bad.R"),
    limit = 5,
    except = "R/bad.R"
  )
  expect_identical(found$detail, "R/bad.R: R cannot parse it")
})

test_that("loc_per_file stops on an except that is no sequence of paths, and general_rules() takes no text except", {
  for (bad in list(1, list("R/a.R", 2), c(a = "R/a.R"), list(NA_character_))) {
    expect_error(
      check_loc_params(list(except = bad), "loc_per_file", "checkit.yml"),
      "^checkit.yml: rules: loc_per_file: except MUST be a sequence of paths"
    )
  }
  expect_identical(
    check_loc_params(list(except = list()), "loc_per_file", "x")$except,
    character(0)
  )
  expect_error(
    general_rules(list(loc_per_file = list(except = "R/a.R"))),
    "texts: loc_per_file MUST be a named list of",
    fixed = TRUE
  )
})
