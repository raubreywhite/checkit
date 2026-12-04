# Each config error that pbn's check_project() documents, other than the
# errors about pbn.yaml and pbn_allow.txt, with pbn's texts.

test_that("a project without the config file stops with the one line to write", {
  p <- local_project()
  unlink(file.path(p$home, "pbn.yml"))
  expect_error(
    run_findings(p),
    paste0(
      "There is no pbn.yml in ",
      p$home,
      ". Create it with this one line:\n\n",
      "extends: house_2026_12_02\n\n",
      "The line names the house rules of check_project(). ",
      "?check_project tells how pbn.yml changes them."
    ),
    fixed = TRUE
  )
})

test_that("invalid YAML, a duplicated key and a tab stop with the message of the yaml package", {
  p <- local_project()
  expect_identical(
    config_error(p, c(house_line, "rules: [a")),
    paste0(
      "pbn.yml is not valid YAML. The yaml package says: Parser error: ",
      "while parsing a flow sequence at line 2, column 8 did not find ",
      "expected ',' or ']' at line 3, column 1"
    )
  )
  expect_identical(
    config_error(
      p,
      c(
        house_line,
        "rules:",
        "  loc_per_file: warn",
        "  loc_per_file: off"
      )
    ),
    paste0(
      "pbn.yml is not valid YAML. The yaml package says: ",
      "Duplicate map key: 'loc_per_file'"
    )
  )
  expect_identical(
    config_error(p, c(house_line, "rules:", "\tloc_per_file: off")),
    paste0(
      "pbn.yml is not valid YAML. The yaml package says: Scanner error: ",
      "while scanning for the next token at line 3, column 1 found ",
      "character that cannot start any token at line 3, column 1"
    )
  )
})

test_that("no key extends, or a set that the folder of sets does not have, stops", {
  p <- local_project()
  sets <- paste0(
    " is not a rule set of pbn 2026.12.20. ",
    "The sets are: house_2026_11_17, house_2026_11_19."
  )
  expect_identical(
    config_error(p, "extends: house_2026.11.17"),
    paste0("pbn.yml: extends: house_2026.11.17", sets)
  )
  expect_identical(
    config_error(p, "extends: [house_2026_11_17, house_2026_11_17]"),
    paste0("pbn.yml: extends: house_2026_11_17 house_2026_11_17", sets)
  )
  expect_identical(
    config_error(p, "extends: notes"),
    paste0("pbn.yml: extends: notes", sets)
  )
  no_extends <- paste0(
    "pbn.yml has no key extends. Add this line:\n\n",
    "extends: house_2026_12_02"
  )
  expect_identical(config_error(p, "rules:\n  loc_per_file: off"), no_extends)
  expect_identical(config_error(p, ""), no_extends)
  expect_identical(config_error(p, "# only a comment"), no_extends)
})

test_that("an unknown key, or a file that is not a map, stops", {
  p <- local_project()
  expect_identical(
    config_error(p, c(house_line, "rule:", "  loc_per_file: off")),
    "pbn.yml: the key rule is not known. The keys are extends, rules, allow and ignore."
  )
  expect_identical(
    config_error(p, "- extends: house_2026_11_17"),
    "pbn.yml MUST be a map with the keys extends, rules, allow and ignore."
  )
  expect_identical(
    config_error(p, c(house_line, "rules: [loc_per_file]")),
    paste0(
      "pbn.yml: rules: MUST be a map from the names of rules, for example ",
      "rules:\n  lower_case_names: ..."
    )
  )
})

test_that("a name that is not a rule stops with the nearest rule, and a reserved name stops with its text", {
  p <- local_project()
  expect_identical(
    config_error(p, c(house_line, "rules:", "  lower_case_name: warn")),
    paste0(
      "pbn.yml: rules: lower_case_name is not a rule of check_project(). ",
      "The nearest rule is lower_case_names."
    )
  )
  expect_identical(
    config_error(p, c(house_line, "allow:", "  cyclomatic: [a.R]")),
    paste0(
      "pbn.yml: allow: cyclomatic is not a rule of check_project(). ",
      "The nearest rule is cyclomatic_complexity."
    )
  )
  for (key in c("rules", "allow")) {
    expect_identical(
      config_error(
        p,
        c(
          house_line,
          paste0(key, ":"),
          if (key == "rules") {
            "  no_row_per_person: off"
          } else {
            "  no_row_per_person: [a]"
          }
        )
      ),
      paste0(
        "pbn.yml: ",
        key,
        ": no_row_per_person is a rule of check_results(), which the rule ",
        "results_contract runs. results_contract is locked, and pbn.yml ",
        "cannot change it. ",
        results_reason
      ),
      info = key
    )
  }
})

test_that("a rule that the set of extends does not have stops with the oldest set that has it", {
  p <- local_project()
  for (key in c("rules", "allow")) {
    expect_identical(
      config_error(
        p,
        c(
          house_line,
          paste0(key, ":"),
          if (key == "rules") {
            "  comment_share: off"
          } else {
            "  comment_share: [a.R]"
          }
        )
      ),
      paste0(
        "pbn.yml: ",
        key,
        ": comment_share is not a rule of the set house_2026_11_17. The ",
        "oldest set with it is house_2026_11_19. To use it, change extends: ",
        "to that set or a newer one."
      ),
      info = key
    )
  }
})

test_that("a parameter that the rule does not have, or the field locked, stops", {
  p <- local_project()
  expect_identical(
    config_error(p, c(house_line, "rules:", "  lower_case_names: {limit: 3}")),
    paste0(
      "pbn.yml: rules: lower_case_names has no parameter limit. ",
      "It has no parameter."
    )
  )
  expect_identical(
    config_error(p, c(house_line, "rules:", "  loc_per_file: {max: 3}")),
    paste0(
      "pbn.yml: rules: loc_per_file has no parameter max. ",
      "Its parameters are: limit."
    )
  )
  expect_identical(
    config_error(
      p,
      c(house_line, "rules:", "  results_contract: {locked: false}")
    ),
    paste0(
      "pbn.yml: rules: results_contract: locked is a field of the rule set, ",
      "and pbn.yml cannot set it."
    )
  )
})

test_that("a level other than fail, warn and off stops", {
  p <- local_project()
  for (level in c(
    "on",
    "yes",
    "no",
    "true",
    "false",
    "y",
    "Off",
    "OFF",
    "FAIL",
    "[warn, off]"
  )) {
    expect_identical(
      config_error(
        p,
        c(house_line, "rules:", paste0("  loc_per_file: ", level))
      ),
      paste0(
        "pbn.yml: rules: loc_per_file",
        if (level == "[warn, off]") {
          paste0(
            " MUST be a level, fail, warn or off, or a map such as ",
            "{level: warn}."
          )
        } else {
          paste0(": level is ", level, ", and it MUST be fail, warn or off.")
        }
      ),
      info = level
    )
  }
})

test_that("a limit that is not a whole number of 1 or more, or a share that is not from 0 to 1, stops", {
  p <- local_project()
  for (limit in c("0", "-1", "1.5", "1e3", "yes", "null")) {
    expect_identical(
      config_error(
        p,
        c(
          house_line,
          "rules:",
          paste0("  cyclomatic_complexity: {limit: ", limit, "}")
        )
      ),
      paste0(
        "pbn.yml: rules: cyclomatic_complexity: limit is ",
        limit,
        ", and it MUST be a whole number of 1 or more."
      ),
      info = limit
    )
  }
  for (limit in c("2", "-0.1", "yes")) {
    expect_identical(
      config_error(
        p,
        c(
          "extends: house_2026_11_19",
          "rules:",
          paste0("  comment_share: {limit: ", limit, "}")
        )
      ),
      paste0(
        "pbn.yml: rules: comment_share: limit is ",
        limit,
        ", and it MUST be a number from 0 to 1, such as 0.25."
      ),
      info = limit
    )
  }
})

test_that("an unknown construct, a value that is not a construct, or an empty forbid stops", {
  p <- local_project()
  constructs <- paste0(
    "local(), assign(), delayedAssign(), assignInNamespace(), ",
    "assignInMyNamespace(), <<-, ->>."
  )
  expect_identical(
    config_error(
      p,
      c(
        house_line,
        "rules:",
        "  no_local_assign: {forbid: [assign(), sapply()]}"
      )
    ),
    paste0(
      "pbn.yml: rules: no_local_assign: forbid holds sapply(), which is not ",
      "a construct of the rule. The constructs are: ",
      constructs
    )
  )
  for (value in c("[1, 2]", "[assign(), yes]")) {
    expect_identical(
      config_error(
        p,
        c(
          house_line,
          "rules:",
          paste0("  no_local_assign: {forbid: ", value, "}")
        )
      ),
      paste0(
        "pbn.yml: rules: no_local_assign: forbid MUST be a list of constructs. ",
        "They are: ",
        constructs
      ),
      info = value
    )
  }
  for (empty in c("{forbid: null}", "{forbid: []}", "\n    forbid:")) {
    expect_identical(
      config_error(
        p,
        c(
          house_line,
          "rules:",
          paste0("  no_local_assign: ", empty)
        )
      ),
      paste0(
        "pbn.yml: rules: no_local_assign: forbid is empty. To turn the rule ",
        "off, set its level to off."
      ),
      info = empty
    )
  }
})

test_that("a value under allow that is not a path stops", {
  p <- local_project()
  hint <- paste0(
    "pbn.yml: allow: unknown_path MUST be a path or a list of paths, for ",
    "example [adhoc/notes.R]. A path that YAML reads as a word such as off, ",
    "yes or no needs quotes. To turn the rule off, write unknown_path: off ",
    "under rules:."
  )
  for (value in c(
    "off",
    "[off, notes.txt]",
    "[y]",
    "yes",
    "true",
    "1",
    "",
    "{a: b}"
  )) {
    expect_identical(
      config_error(
        p,
        c(house_line, "allow:", paste0("  unknown_path: ", value))
      ),
      hint,
      info = value
    )
  }
  for (entry in c("\"/\"", "\".\"", "/etc/x", "./a", "a/../b", "\"a//b\"")) {
    expect_match(
      config_error(
        p,
        c(
          house_line,
          "allow:",
          paste0("  lower_case_names: [", entry, "]")
        )
      ),
      paste0(
        "^pbn\\.yml: allow: lower_case_names: \".*\" is not a path inside ",
        "the project\\. Write a path relative to the project folder, for ",
        "example adhoc or adhoc/notes\\.R\\. An entry covers its path and ",
        "each path under it\\.$"
      ),
      info = entry
    )
  }
  expect_identical(
    config_error(p, c(house_line, "allow:", "  lower_case_names: [a/../b]")),
    paste0(
      "pbn.yml: allow: lower_case_names: \"a/../b\" is not a path inside ",
      "the project. Write a path relative to the project folder, for ",
      "example adhoc or adhoc/notes.R. An entry covers its path and each ",
      "path under it."
    )
  )
})

test_that("a change or an allowed path of a locked rule stops with the reason of the rule", {
  p <- local_project()
  reasons <- c(
    results_contract = results_reason,
    gitexclude_not_tracked = gitexclude_reason
  )
  for (rule in names(reasons)) {
    for (level in c("warn", "off")) {
      write_pbn_yml(p$home, "rules:", paste0("  ", rule, ": ", level))
      expect_error(
        run_findings(p),
        exact_regexp(paste0(
          "pbn.yml: rules: ",
          rule,
          " is locked, so pbn.yml cannot set it to ",
          level,
          ". ",
          reasons[[rule]]
        )),
        info = paste(rule, level)
      )
    }
    write_pbn_yml(p$home, "allow:", paste0("  ", rule, ": [a.R]"))
    expect_error(
      run_findings(p),
      exact_regexp(paste0(
        "pbn.yml: allow: ",
        rule,
        " is locked, so pbn.yml cannot allow a path for it. ",
        reasons[[rule]]
      )),
      info = rule
    )
  }
  # The level fail of a locked rule changes nothing, so it passes.
  write_pbn_yml(p$home, "rules:", "  results_contract: fail")
  found <- run_findings(p)
  expect_identical(found$status[found$rule == "results_contract"], "PASS")
})

test_that("an entry of ignore that is not one top-level folder, is a reserved name, is there twice, or is a file stops", {
  p <- local_project()
  expect_identical(
    config_error(p, c(house_line, "ignore: [archive/old/]")),
    paste0(
      "pbn.yml: the entry ignore: archive/old MUST name one folder at the ",
      "top level, such as archive/."
    )
  )
  for (dot in c("'.'", "'..'")) {
    expect_match(
      config_error(p, c(house_line, paste0("ignore: [", dot, "]"))),
      "MUST name one folder at the top level",
      fixed = TRUE,
      info = dot
    )
  }
  expect_identical(
    config_error(p, c(house_line, "ignore: [1]")),
    "pbn.yml: each entry of ignore MUST be one folder name."
  )
  for (value in c("archive", "{archive: other}")) {
    expect_identical(
      config_error(p, c(house_line, paste0("ignore: ", value))),
      "pbn.yml: ignore MUST be a list of folders, for example ignore: [archive/].",
      info = value
    )
  }
  for (entry in c("v01_functions/", "manuscript", "adhoc", "pbn.yml", ".git")) {
    expect_identical(
      config_error(p, c(house_line, paste0("ignore: [", entry, "]"))),
      paste0(
        "pbn.yml: the entry ignore: ",
        sub("/$", "", entry),
        " is a name of the house layout, which the rules exist to check."
      ),
      info = entry
    )
  }
  # house_2026_11_19 is the floor of the reserved names, so a project of
  # house_2026_11_17 cannot ignore the frozen manifest either.
  expect_match(
    config_error(p, c(house_line, "ignore: [v03_frozen.md5]")),
    "is a name of the house layout",
    fixed = TRUE
  )
  expect_identical(
    config_error(p, c(house_line, "ignore: [archive, archive/]")),
    "pbn.yml: the entry ignore: archive is there twice."
  )
  write_lines(p$home, "notes", "x")
  expect_identical(
    config_error(p, c(house_line, "ignore: [notes]")),
    "pbn.yml: the entry ignore: notes is not a folder. ignore names folders only."
  )
})

test_that("the level off as YAML reads it or in quotes, and a quoted path, pass", {
  p <- local_project()
  for (off in c("off", "\"off\"", "{level: off}")) {
    write_pbn_yml(p$home, "rules:", paste0("  loc_per_file: ", off))
    found <- run_findings(p)
    expect_identical(
      found$status[found$rule == "loc_per_file"],
      "OFF",
      info = off
    )
  }
  write_pbn_yml(
    p$home,
    "rules:",
    "  no_local_assign: {forbid: local()}",
    "allow:",
    "  unknown_path: [notes.txt, \"off\"]",
    "  lower_case_names: adhoc/Notes.txt"
  )
  cx <- do.call(run_context, pbn_args(p)[-1])
  config <- read_config(p$home, cx)
  expect_identical(config$rules$no_local_assign$forbid, "local()")
  expect_identical(config$allow$path, c("notes.txt", "off", "adhoc/Notes.txt"))
  expect_identical(config$rules$results_contract$locked, TRUE)
  expect_identical(config$rules$loc_per_file$limit, 1000L)
})

# The entry of the rule demo_params after the override `lines` of pbn.yml.
# The set gives demo_params an empty sequence, a sequence of three and a
# map of two keys.
override_params <- function(lines) {
  p <- local_project()
  writeLines(
    c(
      set_2026_11_17,
      "demo_params:",
      "  level: warn",
      "  empty: []",
      "  short: [x, y, z]",
      "  calls:",
      "    a: one",
      "    b: two"
    ),
    file.path(p$sets, "house_2026_11_17.yml")
  )
  rules <- c(
    test_rules(),
    list(
      demo_params = rule(
        function(path, files, empty, short, calls) return(no_findings()),
        "no finding",
        "never"
      )
    )
  )
  write_pbn_yml(p$home, "rules:", "  demo_params:", paste0("    ", lines))
  cx <- do.call(run_context, pbn_args(p, rules)[-1])
  return(read_config(p$home, cx)$rules$demo_params)
}

test_that("a sequence override of an empty sequence of the set arrives whole", {
  expect_identical(
    override_params("empty: [Key points, Next steps]"),
    list(
      level = "warn",
      empty = list("Key points", "Next steps"),
      short = c("x", "y", "z"),
      calls = list(a = "one", b = "two"),
      locked = FALSE
    )
  )
})

test_that("a map override changes its keys and keeps the other keys of the set", {
  expect_identical(
    override_params("calls: {b: three}"),
    list(
      level = "warn",
      empty = list(),
      short = c("x", "y", "z"),
      calls = list(a = "one", b = "three"),
      locked = FALSE
    )
  )
})

test_that("a shorter sequence override replaces a sequence of the set whole", {
  expect_identical(
    override_params("short: [q]"),
    list(
      level = "warn",
      empty = list(),
      short = list("q"),
      calls = list(a = "one", b = "two"),
      locked = FALSE
    )
  )
})
