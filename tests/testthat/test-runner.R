test_that("a project that passes gives one PASS line for each rule of the set, in the order of the registry", {
  p <- local_project()
  found <- run_findings(p)
  expect_identical(
    found$rule,
    c(
      "lower_case_names",
      "results_contract",
      "gitexclude_not_tracked",
      "loc_per_file",
      "cyclomatic_complexity",
      "no_local_assign",
      "r_parses",
      "unknown_path"
    )
  )
  expect_identical(unique(found$status), "PASS")
  expect_identical(
    found$detail[found$rule == "loc_per_file"],
    "no .R file has more than 1000 lines"
  )
  expect_identical(names(found), c("rule", "status", "path", "detail"))
})

test_that("a rule gets the parameters of its entry and the set, and each finding gets its fix", {
  p <- local_project()
  write_lines(p$home, "R/Long.R", rep("x <- 1", 3))
  write_lines(p$home, "Notes.txt", "x")
  write_pbn_yml(p$home, "rules:", "  loc_per_file: {limit: 2}")
  found <- run_findings(p)
  expect_identical(
    found[found$rule == "loc_per_file", "detail"],
    with_fix("R/Long.R: 3 lines", "split R/Long.R")
  )
  expect_identical(
    found[found$rule == "unknown_path", "detail"],
    with_fix(
      "Notes.txt: the layout of house_2026_11_17 does not name it",
      "move it"
    )
  )
  expect_identical(
    found[found$rule == "lower_case_names", "status"],
    c("FAIL", "FAIL")
  )
  expect_identical(found[found$rule == "unknown_path", "status"], "WARN")
})

test_that("a file that R cannot parse gets the fix of the syntax, whatever its rule", {
  p <- local_project()
  write_lines(p$home, "R/bad.R", "x <- (")
  found <- run_findings(p)
  expect_identical(
    found$detail[found$rule == "r_parses"],
    with_fix("R/bad.R: R cannot parse it", "correct the syntax of the file")
  )
})

test_that("off runs no rule and prints OFF, and warn turns each FAIL of a rule into WARN", {
  p <- local_project()
  write_lines(p$home, "R/Long.R", rep("x <- 1", 3))
  write_pbn_yml(
    p$home,
    "rules:",
    "  loc_per_file: {limit: 2, level: warn}",
    "  lower_case_names: off"
  )
  found <- run_findings(p)
  expect_identical(
    found[found$rule == "lower_case_names", c("status", "path", "detail")],
    data.frame(status = "OFF", path = "", detail = "off in pbn.yml"),
    ignore_attr = TRUE
  )
  expect_identical(found$status[found$rule == "loc_per_file"], "WARN")
  # A rule that is off does not run.
  sets <- p$sets
  writeLines(
    c(set_2026_11_17, "in_no_set: off"),
    file.path(sets, "house_2026_11_17.yml")
  )
  found <- run_findings(p)
  expect_identical(found$status[found$rule == "in_no_set"], "OFF")
})

test_that("a rule that the set does not have does not run and gives no line", {
  p <- local_project()
  found <- run_findings(p)
  expect_false("in_no_set" %in% found$rule)
  expect_false("comment_share" %in% found$rule)
})

test_that("allow turns a finding under its path into WARN with (allowed), and a stale entry warns", {
  p <- local_project()
  write_lines(p$home, "adhoc/Notes.txt", "x")
  write_lines(p$home, "adhoc/Old/Data.csv", "x")
  write_lines(p$home, "adhoc2/X.R", "x <- 1")
  write_pbn_yml(
    p$home,
    "allow:",
    "  lower_case_names: [adhoc/, nothing/here]",
    "  loc_per_file: [R/ok.R]"
  )
  found <- run_findings(p)
  lower <- found[found$rule == "lower_case_names", ]
  expect_identical(
    lower$path,
    c("adhoc/Notes.txt", "adhoc/Old", "adhoc/Old/Data.csv", "adhoc2/X.R")
  )
  expect_identical(lower$status, c("WARN", "WARN", "WARN", "FAIL"))
  expect_identical(
    lower$detail[1],
    with_fix(
      "adhoc/Notes.txt: a capital letter in the name (allowed)",
      "rename it in lower case"
    )
  )
  allow <- found[found$rule == "allow", ]
  expect_identical(allow$status, c("WARN", "WARN"))
  expect_identical(allow$path, c("pbn.yml", "pbn.yml"))
  expect_identical(
    allow$detail,
    c(
      with_fix(
        "pbn.yml: the entry allow: lower_case_names: nothing/here matches no finding",
        "remove the entry from pbn.yml"
      ),
      with_fix(
        "pbn.yml: the entry allow: loc_per_file: R/ok.R matches no finding",
        "remove the entry from pbn.yml"
      )
    )
  )
  write_pbn_yml(
    p$home,
    "rules:",
    "  loc_per_file: off",
    "allow:",
    "  loc_per_file: [R/ok.R]"
  )
  found <- run_findings(p)
  expect_identical(
    found$detail[found$rule == "allow"],
    with_fix(
      paste0(
        "pbn.yml: the entry allow: loc_per_file: R/ok.R matches no finding, ",
        "because the rule is off"
      ),
      "remove the entry from pbn.yml"
    )
  )
})

test_that("an ignored folder gives no finding of a rule that is not locked, and a locked rule still reads it", {
  p <- local_project()
  write_lines(p$home, "archive/Old_Run.R", "assign(\"y\", 1)")
  write_lines(p$home, "archive/data_gitexclude.csv", "x")
  write_lines(p$home, "archive2/Old.R", "x <- 1")
  found <- run_findings(p)
  expect_true(
    "archive/Old_Run.R" %in% found$path[found$rule == "no_local_assign"]
  )
  for (entry in c("archive", "archive/")) {
    write_pbn_yml(p$home, paste0("ignore: [", entry, "]"))
    found <- run_findings(p)
    expect_identical(
      unique(found$rule[grepl("^archive/", found$path)]),
      "gitexclude_not_tracked",
      info = entry
    )
    expect_identical(
      found$status[found$rule == "gitexclude_not_tracked"],
      "FAIL",
      info = entry
    )
    expect_true(
      "archive2/Old.R" %in% found$path[found$rule == "lower_case_names"],
      info = entry
    )
  }
})

test_that("the report prints the line of the rules, one line for each finding and the count line", {
  p <- local_project()
  write_lines(p$home, "R/Long.R", rep("x <- 1", 3))
  write_pbn_yml(
    p$home,
    "rules:",
    "  loc_per_file: {limit: 2}",
    "  cyclomatic_complexity: off",
    "allow:",
    "  lower_case_names: [R/Long.R]",
    "ignore: [archive/, old/]"
  )
  lines <- run_report(p)
  expect_identical(
    as.vector(lines),
    c(
      "Rules: house_2026_11_17, 2 overrides, 1 allowed path, 2 ignored folders (pbn.yml)",
      "WARN  lower_case_names  R/Long.R: a capital letter in the name (allowed). Fix: rename it in lower case.",
      "PASS  results_contract  every results file passes",
      "PASS  gitexclude_not_tracked  no path with gitexclude in its name",
      "FAIL  loc_per_file  R/Long.R: 3 lines. Fix: split R/Long.R.",
      "OFF  cyclomatic_complexity  off in pbn.yml",
      "PASS  no_local_assign  no .R file uses local() assign() delayedAssign() assignInNamespace() assignInMyNamespace() <<- ->>",
      "PASS  r_parses  R parses every .R file",
      "PASS  unknown_path  the layout names each top-level path",
      "5 PASS, 1 WARN, 1 FAIL, 1 OFF"
    )
  )
  expect_identical(
    attr(lines, "counts"),
    c(PASS = 5L, WARN = 1L, FAIL = 1L, SKIP = 0L, OFF = 1L)
  )
  expect_identical(nrow(attr(lines, "findings")), 8L)
  write_pbn_yml(p$home, "rules:", "  loc_per_file: off", "ignore: [archive/]")
  expect_identical(
    run_report(p)[1],
    "Rules: house_2026_11_17, 1 override, 0 allowed paths, 1 ignored folder (pbn.yml)"
  )
})

test_that("check_folder() prints the report, and quits with status 1 after a FAIL when not interactive", {
  p <- local_project()
  quits <- numeric(0)
  local_mocked_bindings(quit_r = function(status) {
    quits <<- c(quits, status)
    return(invisible(NULL))
  })
  out <- capture.output(found <- do.call(check_folder, pbn_args(p)))
  expect_identical(out, as.vector(run_report(p)))
  expect_identical(quits, numeric(0))
  expect_identical(found, run_findings(p))
  write_lines(p$home, "Bad.txt", "x")
  capture.output(do.call(check_folder, pbn_args(p)))
  expect_identical(quits, 1)
})

test_that("a SKIP of a rule at the level fail stays SKIP, with no fix", {
  p <- local_project()
  write_pbn_yml(p$home, "rules:", "  unknown_path: fail")
  found <- run_findings(p, skip_rules())
  skip <- found[found$rule == "unknown_path", ]
  expect_identical(skip$status, "SKIP")
  expect_identical(skip$path, "R/ok.R")
  expect_identical(skip$detail, "R/ok.R: no source to check")
})

test_that("a SKIP of a rule at the level warn stays SKIP, with no fix", {
  p <- local_project()
  found <- run_findings(p, skip_rules())
  skip <- found[found$rule == "unknown_path", ]
  expect_identical(skip$status, "SKIP")
  expect_identical(skip$path, "R/ok.R")
  expect_identical(skip$detail, "R/ok.R: no source to check")
})

test_that("allow does not change a SKIP, and an entry that matches only a SKIP warns", {
  p <- local_project()
  write_pbn_yml(p$home, "allow:", "  unknown_path: [R/ok.R]")
  found <- run_findings(p, skip_rules())
  skip <- found[found$rule == "unknown_path", ]
  expect_identical(skip$status, "SKIP")
  expect_identical(skip$detail, "R/ok.R: no source to check")
  allow <- found[found$rule == "allow", ]
  expect_identical(allow$status, "WARN")
  expect_identical(allow$path, "pbn.yml")
  expect_identical(
    allow$detail,
    paste0(
      "pbn.yml: the entry allow: unknown_path: R/ok.R matches no finding. ",
      "Fix: remove the entry from pbn.yml."
    )
  )
})

test_that("the count line holds SKIP after FAIL only when a finding is a SKIP", {
  p <- local_project()
  write_lines(p$home, "R/Long.R", rep("x <- 1", 3))
  write_pbn_yml(
    p$home,
    "rules:",
    "  loc_per_file: {limit: 2}",
    "  cyclomatic_complexity: off"
  )
  lines <- run_report(p, skip_rules())
  expect_identical(
    lines[length(lines)],
    "4 PASS, 0 WARN, 2 FAIL, 1 SKIP, 1 OFF"
  )
  expect_identical(
    lines[length(lines) - 1],
    "SKIP  unknown_path  R/ok.R: no source to check"
  )
  expect_identical(
    attr(lines, "counts"),
    c(PASS = 4L, WARN = 0L, FAIL = 2L, SKIP = 1L, OFF = 1L)
  )
  lines <- run_report(p)
  expect_identical(lines[length(lines)], "5 PASS, 0 WARN, 2 FAIL, 1 OFF")
  expect_identical(
    attr(lines, "counts"),
    c(PASS = 5L, WARN = 0L, FAIL = 2L, SKIP = 0L, OFF = 1L)
  )
})

test_that("check_folder() does not quit after a SKIP when not interactive", {
  p <- local_project()
  quits <- numeric(0)
  local_mocked_bindings(quit_r = function(status) {
    quits <<- c(quits, status)
    return(invisible(NULL))
  })
  out <- capture.output(
    found <- do.call(check_folder, pbn_args(p, skip_rules()))
  )
  expect_identical(sort(unique(found$status)), c("PASS", "SKIP"))
  expect_identical(quits, numeric(0))
  # The same session quits after a FAIL, so it is not interactive.
  write_lines(p$home, "Bad.txt", "x")
  capture.output(do.call(check_folder, pbn_args(p, skip_rules())))
  expect_identical(quits, 1)
})

test_that("a folder that does not exist stops before the config is read", {
  p <- local_project()
  p$home <- file.path(p$home, "none")
  expect_error(
    run_findings(p),
    paste0("The project folder does not exist: ", p$home),
    fixed = TRUE
  )
})

test_that("checkit_messages() gives the five texts of checkit", {
  m <- checkit_messages()
  expect_identical(
    names(m),
    c("program", "version", "check_function", "help", "starter_line")
  )
  expect_identical(m$program, "checkit")
  expect_identical(m$check_function, "check_folder()")
  expect_identical(m$help, "?check_folder")
})

test_that("set_date() and set_is_from() read the date of a set with the set pattern", {
  expect_identical(
    set_date("checkit_2026_12_03", default_set_pattern),
    as.Date("2026-12-03")
  )
  expect_true(set_is_from(
    "house_2026_11_19",
    "house_2026_11_17",
    house_pattern
  ))
  expect_false(set_is_from(
    "house_2026_11_17",
    "house_2026_11_19",
    house_pattern
  ))
})

test_that("folder_entries() reads the files that git does not ignore in a git repository, and the disk otherwise", {
  skip_if_not(nzchar(Sys.which("git")), "git is not installed")
  home <- withr::local_tempdir()
  write_lines(home, "a/b.R", "x")
  write_lines(home, "skip.log", "x")
  write_lines(home, ".DS_Store", "x")
  writeLines("*.log", file.path(home, ".gitignore"))
  expect_setequal(
    folder_entries(home),
    c(".gitignore", "a", "a/b.R", "skip.log")
  )
  system2("git", c("-C", shQuote(home), "init", "-q"))
  expect_setequal(folder_entries(home), c(".gitignore", "a/b.R", "a"))
  expect_setequal(folder_entries(home, "a"), ".gitignore")
})
