# Compares the 11 rules that moved from pbn to checkit, and the runner of
# checkit, with pbn 2026.12.20 on the test projects of pbn.
#
# Run it from the top folder of checkit:
#
#   Rscript compat/rules_parity.R --pbn <pbn checkout> --lib <library>
#
# <library> MUST hold pbn, built from `git archive b4d9bb5` of the pbn
# checkout, and the checkit to test. The script exports b4d9bb5 of the pbn
# checkout to a temporary folder, and sources its tests/testthat/helper-*.R
# into an environment whose parent is the namespace of pbn.
#
# For each fixture, the script compares with identical():
# - each of the 11 moved rules: pbn:::rule_<name>(path, <params>) against
#   general_rules(texts = pbn_texts)[[name]]$fn(path, <scope>, <params>).
#   <params> are the parameters of the rule in pbn:::read_rules(path), so a
#   limit of pbn.yml counts. When the set of the fixture does not have the
#   rule, or turns it off, <params> are those of the rule in
#   house_2026_12_02, the same on both sides.
# - the composed run: the lines and the findings of pbn:::project_report()
#   against checkit::folder_report() and checkit::folder_findings().
# It exits 1 with each difference, and 1 when a moved rule has no FAIL (or
# WARN, for a rule at the level warn) or no PASS over the fixtures.
#
# The choices of this script:
# - The registry is compose_rules(<the rules of pbn:::project_rules() other
#   than the 11, adapted to checkit::rule()>, general_rules(texts =
#   pbn_texts)), then put in the order of pbn:::project_rules().
#   compose_rules() keeps the order of first appearance, so without the
#   reorder the 11 rules print after the rules of pbn. rule_set_pinned is
#   last, and no pbn set names it, so it does not run.
# - The slot check compares the body and the environment of each of the 11
#   functions with those of general_rules()[[name]]$fn. identical() on the
#   function fails for the 3 rules whose text arguments pbn_texts sets,
#   because general_rules(texts) changes their formals.
# - A fixture copies the state of a test that has the finding. A test with
#   more than one such state gives one fixture for each, with the state, the
#   allow entry or the rules of pbn.yml in brackets after the label.
# - The helpers that a test file defines at its top level, such as
#   local_project_19(), are evaluated from the export into an environment of
#   that file, whose parent is the environment of the helper-*.R files.
# - The withr frame of each fixture is the global environment, and
#   withr::deferred_run(globalenv()) at the end removes the folders. Each
#   fixture is compared just after it is built, while the
#   GIT_CEILING_DIRECTORIES of its local_project() is set.
# - A fixture counts as a FAIL (or WARN) of a rule as expect_rule_red() of
#   pbn counts it: a finding with the level of the rule in the config of the
#   fixture, without "(allowed)". It counts as a PASS when the rule has a
#   PASS row.
# - The test of a missing git (a mocked git_binary()) is not a fixture.

started <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(flag) {
  at <- match(flag, args)
  if (is.na(at) || at == length(args)) {
    stop("Give ", flag, " <value>.", call. = FALSE)
  }
  return(args[[at + 1]])
}
pbn_checkout <- normalizePath(arg_value("--pbn"), mustWork = TRUE)
lib <- normalizePath(arg_value("--lib"), mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
for (pkg in c("pbn", "checkit")) {
  where <- dirname(find.package(pkg))
  if (!identical(normalizePath(where), lib)) {
    stop(pkg, " loads from ", where, ", not from ", lib, call. = FALSE)
  }
}
cat(
  "pbn ",
  as.character(utils::packageVersion("pbn")),
  " from ",
  find.package("pbn"),
  "\ncheckit ",
  as.character(utils::packageVersion("checkit")),
  " from ",
  find.package("checkit"),
  "\n",
  sep = ""
)
pbn_ns <- asNamespace("pbn")
pbn_fn <- function(name) return(get(name, envir = pbn_ns))

# The tests of pbn at b4d9bb5 ------------------------------------------------

export <- tempfile("pbn_b4d9bb5_")
dir.create(export)
tar_file <- file.path(export, "pbn.tar")
status <- system2(
  "git",
  c("-C", shQuote(pbn_checkout), "archive", "-o", shQuote(tar_file), "b4d9bb5")
)
if (status != 0) {
  stop("git archive b4d9bb5 failed in ", pbn_checkout, call. = FALSE)
}
utils::untar(tar_file, exdir = export)
tests <- file.path(export, "tests", "testthat")

helpers <- new.env(parent = pbn_ns)
for (h in sort(list.files(tests, "^helper-.*\\.R$", full.names = TRUE))) {
  sys.source(h, envir = helpers)
}

# The environment of the test file `file`: each top-level assignment of the
# file, evaluated with the helpers as the parent.
test_file_env <- function(file) {
  env <- new.env(parent = helpers)
  exprs <- parse(file.path(tests, file), keep.source = FALSE)
  for (e in exprs) {
    is_assign <- is.call(e) &&
      as.character(e[[1]]) %in% c("<-", "=") &&
      is.symbol(e[[2]])
    if (is_assign) {
      eval(e, envir = env)
    }
  }
  return(env)
}

# The pbn texts and the pbn scope --------------------------------------------

moved <- c(
  "lower_case_names",
  "frozen_versions_unchanged",
  "changelog_with_code",
  "gitexclude_not_tracked",
  "loc_per_file",
  "cyclomatic_complexity",
  "comment_share",
  "no_environment_variables",
  "no_local_assign",
  "no_escape_hatches",
  "no_absolute_paths"
)
pbn_defs <- pbn_fn("project_rules")()

frozen_fix <- function(detail) {
  if (grepl(pbn_fn("frozen_missing_pattern"), detail)) {
    return(pbn_fn("frozen_missing_fix")(detail))
  }
  return(pbn_fn("frozen_fix"))
}

pbn_texts <- lapply(stats::setNames(moved, moved), function(name) {
  return(list(pass_detail = pbn_defs[[name]][[2]], fix = pbn_defs[[name]][[3]]))
})
pbn_texts$frozen_versions_unchanged$fix <- frozen_fix
pbn_texts$frozen_versions_unchanged$writer <- "pbn::freeze_version()"
pbn_texts$gitexclude_not_tracked$holds <- "data for each person"
pbn_texts$gitexclude_not_tracked$locked_reason <-
  pbn_fn("locked_reasons")[["gitexclude_not_tracked"]]
pbn_texts$no_absolute_paths$exempt_calls <- c(pbn = "initialize_project")

pbn_messages <- list(
  program = "pbn",
  version = as.character(utils::packageVersion("pbn")),
  check_function = "check_project()",
  help = "?check_project",
  starter_line = pbn_fn("starter_line")()
)

# The files of each rule, as pbn selects them, with the folders `ignore` of
# the key ignore left out.
pbn_scope <- function(path, ignore) {
  entries <- pbn_fn("project_entries")(path, ignore)
  is_dir <- dir.exists(file.path(path, entries))
  newest_only <- pbn_fn("newest_only")
  code <- entries[
    grepl("\\.[rR]$", entries) &
      !grepl(pbn_fn("one_file_pattern"), entries) &
      !pbn_fn("is_built_output_copy")(entries) &
      !is_dir
  ]
  runs <- entries[grepl(pbn_fn("run_script_pattern"), entries) & !is_dir]
  folders <- entries[grepl(pbn_fn("functions_pattern"), entries) & is_dir]
  functions <- entries[
    dirname(entries) %in% folders & grepl("\\.[rR]$", entries) & !is_dir
  ]
  scripts <- newest_only(path, c(runs, functions))
  name <- basename(entries)
  exempt <- name %in%
    c(
      "README.md",
      "CHANGELOG.md",
      "AGENTS.md",
      "CLAUDE.md",
      "LICENSE",
      "DESCRIPTION"
    ) |
    entries == "background" |
    startsWith(entries, "background/") |
    pbn_fn("is_root_tool_file")(path, entries) |
    (dirname(entries) %in%
      c("manuscript/manual", "manuscript/draft") &
      grepl(pbn_fn("manual_pattern"), name))
  return(list(
    entries = entries,
    code = newest_only(path, code),
    scripts = scripts,
    scripts_sorted = sort(scripts, method = "radix"),
    exempt_paths = entries[exempt],
    changelog_code = "^v[0-9]{2}_run\\.R$|^v[0-9]{2}_functions/",
    frozen = pbn_frozen(
      path,
      entries[grepl(pbn_fn("frozen_pattern"), entries) & !is_dir],
      runs,
      folders
    )
  ))
}

# The expected manifests of pbn: first each version but the newest without
# its vNN_frozen.md5, then each vNN_frozen.md5 of `frozen`, which covers the
# run script and the functions folder of its version.
pbn_frozen <- function(path, frozen, runs, folders) {
  versions <- sort(unique(substr(c(runs, folders), 1, 3)), method = "radix")
  newest <- versions[length(versions)]
  missing <- setdiff(versions[-length(versions)], substr(frozen, 1, 3))
  absent <- lapply(missing, function(v) {
    file <- paste0(v, "_frozen.md5")
    return(list(
      manifest = file,
      covers = character(0),
      missing_detail = paste0(
        file,
        ": missing, and ",
        v,
        " is older than the newest version ",
        newest
      )
    ))
  })
  present <- lapply(frozen, function(f) {
    return(list(
      manifest = f,
      covers = names(pbn_fn("frozen_md5")(path, substr(f, 1, 3))),
      missing_detail = NULL
    ))
  })
  return(c(absent, present))
}

# The registry ---------------------------------------------------------------

# The rule function of pbn `fn`, as a function of checkit: it takes `files`
# and leaves it out, and keeps the other arguments of `fn`, `set` too.
adapt_fn <- function(fn) {
  own <- names(formals(fn))[-1]
  out <- function(path, files) NULL
  formals(out) <- c(alist(path = , files = ), formals(fn)[-1])
  body(out) <- as.call(c(
    list(fn, quote(path)),
    stats::setNames(lapply(own, as.name), own)
  ))
  return(out)
}

adapt_rule <- function(name) {
  def <- pbn_defs[[name]]
  fix <- def[[3]]
  if (name == "readme_and_changelog") {
    fix <- function(detail) {
      if (startsWith(detail, pbn_fn("changelog_manual_detail"))) {
        return(pbn_fn("changelog_manual_fix"))
      }
      return(def[[3]])
    }
  }
  if (name == "frozen_versions_unchanged") {
    fix <- frozen_fix
  }
  reasons <- pbn_fn("locked_reasons")
  return(checkit::rule(
    adapt_fn(def[[1]]),
    def[[2]],
    fix,
    locked_reason = if (name %in% names(reasons)) reasons[[name]]
  ))
}

pbn_others <- lapply(
  stats::setNames(
    setdiff(names(pbn_defs), moved),
    setdiff(names(pbn_defs), moved)
  ),
  adapt_rule
)
general <- checkit::general_rules(texts = pbn_texts)
composed <- checkit::compose_rules(pbn_others, general)
composed <- composed[c(
  names(pbn_defs),
  setdiff(names(composed), names(pbn_defs))
)]

# Each moved slot of the registry holds the function of checkit.
plain <- checkit::general_rules()
for (name in moved) {
  ours <- identical(body(composed[[name]]$fn), body(plain[[name]]$fn)) &&
    identical(environment(composed[[name]]$fn), asNamespace("checkit"))
  if (!ours) {
    stop(
      "The slot ",
      name,
      " of the composed registry does not hold the function of checkit.",
      call. = FALSE
    )
  }
}
cat(
  "Each of the",
  length(moved),
  "moved slots holds the function of checkit.\n"
)

pbn_reserved <- stats::setNames(
  rep(
    paste0(
      "is a rule of check_results(), which the rule results_contract runs. ",
      "results_contract is locked, and pbn.yml cannot change it. ",
      pbn_fn("locked_reasons")[["results_contract"]]
    ),
    length(pbn_fn("results_rule_names"))
  ),
  pbn_fn("results_rule_names")
)
reserved_ignore <- function(set) {
  floor <- if (pbn_fn("set_is_from")(set, "house_2026_11_19")) {
    set
  } else {
    "house_2026_11_19"
  }
  return(pbn_fn("layout_patterns")(floor))
}
checkit_args <- list(
  config = "pbn.yml",
  rules = composed,
  sets = system.file("rules", package = "pbn"),
  scope = pbn_scope,
  messages = pbn_messages,
  set_pattern = "^house_([0-9]{4})_([0-9]{2})_([0-9]{2})$",
  reserved_ignore = reserved_ignore,
  reserved_rules = pbn_reserved
)

# The fixtures ---------------------------------------------------------------

# Each fixture is a list: `file` and `label`, the test of pbn that it
# copies, and `build`, a function of a withr frame that builds the project
# and returns its folder.
fixtures <- list()
fixture <- function(file, label, build, env = NULL) {
  if (is.null(env)) {
    env <- if (startsWith(file, "helper-")) helpers else file_envs[[file]]
  }
  environment(build) <- env
  fixtures[[length(fixtures) + 1]] <<- list(
    file = file,
    label = label,
    build = build
  )
  return(invisible(NULL))
}
file_envs <- lapply(
  stats::setNames(
    nm = c(
      "test-check_project.R",
      "test-rules_2026_11_19.R",
      "test-rules_changelog.R",
      "test-rules_ignore.R",
      "test-rules_2026_12_01.R",
      "test-rules_2026_12_02.R",
      "test-newest_version_only.R",
      "test-initialize_project.R"
    )
  ),
  test_file_env
)
for (f in c(
  "test-check_project_scenarios.R",
  "test-check_rules_code.R",
  "test-gitexclude.R",
  "test-rules.R"
)) {
  file_envs[[f]] <- new.env(parent = helpers)
}


# Puts the function `fn`, a step that two fixtures of the test file `file`
# share, into the environment of that file as `name`.
own_helper <- function(file, name, fn) {
  environment(fn) <- file_envs[[file]]
  assign(name, fn, envir = file_envs[[file]])
  return(invisible(NULL))
}

# The project of helper-project.R, and its variants.
fixture("helper-project.R", "local_project()", function(env) {
  return(local_project(env = env)$home)
})
fixture("helper-project.R", "local_project_26()", function(env) {
  return(local_project_26(env = env)$home)
})
fixture("helper-rules_display.R", "local_project_27()", function(env) {
  return(local_project_27(env = env)$home)
})
fixture("helper-cohort.R", "local_cohort_project()", function(env) {
  return(local_cohort_project(env = env)$home)
})
for (variant in c("findings", "allowed", "git")) {
  fixture(
    "test-rules.R",
    paste0(
      "a project with only extends gives the output of pbn before pbn.yml, ",
      "with the line of the rules and the count of OFF (make_project_variant ",
      "\"",
      variant,
      "\" of helper-variants.R)"
    ),
    eval(bquote(function(env) {
      p <- local_project(env = env)
      allow <- make_project_variant(p, .(variant))
      if (length(allow) > 0) {
        write_pbn_yml(
          p$home,
          "allow:",
          paste0("  ", names(allow), ": [", unlist(allow), "]")
        )
      }
      return(p$home)
    }))
  )
}

# test-check_project.R
fixture(
  "test-check_project.R",
  "lower_case_names fails on a capital letter in a name",
  function(env) {
    p <- local_project(env = env)
    write_lines(p$home, "adhoc/Notes.txt", "x")
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  "lower_case_names fails on a capital letter in a folder name",
  function(env) {
    p <- local_project(env = env)
    dir.create(file.path(p$home, "adhoc", "Old"))
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  "loc_per_file fails on a file with 1001 code lines and passes 1000",
  function(env) {
    p <- local_project(env = env)
    write_lines(p$home, "adhoc/long.R", paste0("x", seq_len(1001), " <- 1"))
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  paste(
    "cyclomatic_complexity passes a function that scores 15 and fails one",
    "that scores 16, with the file, the name and the score"
  ),
  function(env) {
    p <- local_project(env = env)
    write_lines(
      p$home,
      "v01_functions/branchy.R",
      c(branchy_function("fit_a", 15), branchy_function("fit_b", 20))
    )
    write_lines(p$home, "adhoc/more.R", branchy_function("tidy", 16))
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  paste(
    "cyclomatic_complexity scores a function in a top-level list, ignores",
    "top-level code, and counts a nested function toward its parent"
  ),
  function(env) {
    p <- local_project(env = env)
    write_lines(
      p$home,
      "v01_functions/zz_cfg.R",
      c(
        "helpers <- list(",
        "  size = 3,",
        "  pick = function(x) {",
        paste0("    if (x == ", 1:15, ") x <- 1"),
        "    return(x)",
        "  }",
        ")",
        "# Top-level code that is not a function is not scored.",
        paste0("if (x == ", 1:30, ") y <- 1"),
        "outer <- function(x) {",
        "  inner <- function(y) {",
        paste0("    if (y == ", 1:8, ") y <- 1"),
        "    return(y)",
        "  }",
        paste0("  if (x == ", 1:8, ") x <- inner(x)"),
        "  return(x)",
        "}"
      )
    )
    return(p$home)
  }
)
label_cc_skip <- paste(
  "cyclomatic_complexity skips a file that R cannot parse, which",
  "loc_per_file fails, and an allowed file warns"
)
fixture(
  "test-check_project.R",
  paste(label_cc_skip, "(state 1)"),
  function(env) {
    p <- local_project(env = env)
    write_lines(p$home, "adhoc/broken.R", "f <- function( {")
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  paste(label_cc_skip, "(state 2)"),
  function(env) {
    p <- local_project(env = env)
    write_lines(p$home, "adhoc/more.R", branchy_function("tidy", 16))
    write_pbn_yml(p$home, "allow:", "  cyclomatic_complexity: [adhoc/more.R]")
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  "no_environment_variables fails on Sys.getenv in a functions folder",
  function(env) {
    p <- local_project(env = env)
    write_lines(
      p$home,
      "v01_functions/double_it.R",
      c("double_it <- function(x) return(2 * x)", "key <- Sys.getenv(\"KEY\")")
    )
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  "no_environment_variables fails on Sys.setenv in a run script",
  function(env) {
    p <- local_project(env = env)
    lines <- c(
      readLines(file.path(p$home, "v01_run.R")),
      "Sys.setenv(KEY = \"1\")"
    )
    writeLines(lines, file.path(p$home, "v01_run.R"))
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  paste(
    "no_local_assign fails each construct at top level and inside a",
    "function, with the file, the line and the construct"
  ),
  function(env) {
    p <- local_project(env = env)
    write_lines(
      p$home,
      "v01_functions/zz_bad.R",
      c(
        "a <- local({",
        "  1",
        "})",
        "assign(\"b\", 1)",
        "base::assign(\"c\", 1)",
        "base::local(1)",
        "delayedAssign(\"d\", 1)",
        "utils::assignInNamespace(\"e\", 1, \"stats\")",
        "assignInMyNamespace(\"f\", 1)",
        "g <<- 1",
        "1 ->> h",
        "nested <- function(x) {",
        "  y <- local(x)",
        "  assign(\"z\", x)",
        "  delayedAssign(\"w\", x)",
        "  i <<- x",
        "  x ->> j",
        "  return(y)",
        "}"
      )
    )
    write_lines(p$home, "adhoc/early.R", c("a <- 1", "assign(\"b\", a)"))
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  "no_local_assign gives the right lines in a file with CR LF line ends",
  function(env) {
    p <- local_project(env = env)
    writeBin(
      charToRaw(paste0(
        "x <- 1\r\n",
        "\r\n",
        "f <- function() {\r\n",
        "  # assign() in a comment\r\n",
        "  assign(\"a\", 1)\r\n",
        "}\r\n",
        "y <<- 2\r\n"
      )),
      file.path(p$home, "adhoc_crlf.R")
    )
    return(p$home)
  }
)
label_la_skip <- paste(
  "no_local_assign skips a file that R cannot parse, which loc_per_file",
  "fails, and an allowed file warns"
)
fixture(
  "test-check_project.R",
  paste(label_la_skip, "(state 1)"),
  function(env) {
    p <- local_project(env = env)
    write_lines(
      p$home,
      "adhoc/broken.R",
      c("assign(\"a\", 1)", "f <- function( {")
    )
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  paste(label_la_skip, "(state 2)"),
  function(env) {
    p <- local_project(env = env)
    write_lines(
      p$home,
      "adhoc/more.R",
      c("a <- 1", "assign(\"b\", 2)", "c <<- 3")
    )
    write_pbn_yml(p$home, "allow:", "  no_local_assign: [adhoc/more.R]")
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  "an allowed finding becomes WARN with (allowed)",
  function(env) {
    p <- local_project(env = env)
    write_lines(p$home, "adhoc/Notes.txt", "x")
    write_pbn_yml(p$home, "allow:", "  lower_case_names: [adhoc/Notes.txt]")
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  "a stale allowlist entry is a WARN",
  function(env) {
    p <- local_project(env = env)
    write_pbn_yml(p$home, "allow:", "  loc_per_file: [adhoc/gone.R]")
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  "check_project reads only the files that git does not ignore (state 2)",
  function(env) {
    p <- local_project(env = env)
    writeLines(c("v01_results/", "Notes.TXT"), file.path(p$home, ".gitignore"))
    git_in(p$home, "init", "-q")
    write_lines(p$home, "adhoc/Notes.TXT", "x")
    write_lines(p$home, ".DS_Store", "x")
    write_lines(p$home, "adhoc/.DS_Store", "x")
    writeLines("v01_results/", file.path(p$home, ".gitignore"))
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  "check_project quits with status 1 after it prints every line (state 2)",
  function(env) {
    p <- local_project(env = env)
    write_lines(p$home, "adhoc/Notes.txt", "x")
    return(p$home)
  }
)
fixture(
  "test-check_project.R",
  paste(
    "each WARN and FAIL of check_project ends with the fix of its rule, and",
    "the rules, levels and columns stay"
  ),
  function(env) {
    p <- local_project(env = env)
    write_lines(
      p$home,
      "v01_functions/paths.R",
      "read_d <- function() return(utils::read.csv(\"/home/ana/project/d.csv\"))"
    )
    write_lines(p$home, "adhoc/broken.R", "f <- function( {")
    write_lines(p$home, "notes.txt", "x")
    write_pbn_yml(p$home, "allow:", "  lower_case_names: [adhoc/Gone.txt]")
    return(p$home)
  }
)

# test-check_project_scenarios.R
fixture(
  "test-check_project_scenarios.R",
  "manuscript_reads_real fails on an .R file that R cannot parse (state 1)",
  function(env) {
    p <- local_project(env = env)
    write_lines(p$home, "manuscript/built/v01/tables.R", "x <- (")
    return(p$home)
  }
)

# test-check_rules_code.R
fixture(
  "test-check_rules_code.R",
  paste(
    "no_absolute_paths fails each absolute string with its file and line,",
    "cut at 40 characters, and passes comments and the arguments of",
    "initialize_project(), also one_file_home, but not those of",
    "to_one_file()"
  ),
  function(env) {
    p <- local_project(env = env)
    long <- paste0("/home/someone/", strrep("a", 40), "/x.csv")
    write_lines(
      p$home,
      "v01_functions/paths.R",
      c(
        "# A comment with /home/a/b does not count.",
        "read_codes <- function() {",
        "  x <- utils::read.csv(\"/home/a/codes.csv\")",
        "  y <- file.path(pbn::folder(\"main\"), \"d.csv\")",
        "  z <- sub(\"/.*$\", \"\", \"a/b\")",
        paste0("  w <- \"", long, "\""),
        "  return(list(x, y, z, w, 'C:\\\\data'))",
        "}"
      )
    )
    write_lines(
      p$home,
      "adhoc/server.R",
      c(
        "pbn::initialize_project(",
        "  version = \"v01\",",
        "  home = \".\",",
        "  folders = c(main = \"../data\"),",
        "  one_file_home = \"N:/x\",",
        "  one_file_folders = c(main = \"N:/durable/data\")",
        ")",
        "pbn::to_one_file(home = \"N:/durable/other\")"
      )
    )
    return(p$home)
  }
)
label_one_file <- paste(
  "the file vNN_one_file.R is a known path, no code rule reads it, and no",
  "rule takes it for a run script"
)
one_file_project <- function(env) {
  p <- local_project(env = env)
  write_lines(
    p$home,
    "v01_one_file.R",
    c(
      "setwd(\"N:/durable/x\")",
      "f <- function() local({ x <<- 1 })",
      paste0("g <- function(x) {", strrep(" if (x) x <- 1;", 20), " x }"),
      paste0("x", seq_len(1001), " <- 1")
    )
  )
  write_lines(p$home, "v02_one_file.R", "setwd(\"/home/a/b\")")
  return(p)
}
own_helper("test-check_rules_code.R", "one_file_project", one_file_project)
fixture(
  "test-check_rules_code.R",
  paste(label_one_file, "(state 1)"),
  function(env) {
    return(one_file_project(env)$home)
  }
)
fixture(
  "test-check_rules_code.R",
  paste(label_one_file, "(state 2)"),
  function(env) {
    p <- one_file_project(env)
    file.rename(
      file.path(p$home, "v01_one_file.R"),
      file.path(p$home, "adhoc", "one_file.R")
    )
    return(p$home)
  }
)
fixture(
  "test-check_rules_code.R",
  paste(
    "no_absolute_paths fails file.path() and fs::path() that start from a",
    "string, and passes those that start from a name or a call"
  ),
  function(env) {
    p <- local_project(env = env)
    long <- strrep("d", 50)
    write_lines(
      p$home,
      "v01_functions/paths.R",
      c(
        "make_paths <- function(dir) {",
        "  a <- file.path(\"/\", \"data\")",
        "  b <- file.path(\"data\", \"x.csv\")",
        "  c <- base::file.path(\"results\", \"a.csv\")",
        "  d <- fs::path(\"results\", \"a.csv\")",
        paste0("  e <- file.path(\"", long, "\")"),
        "  f <- file.path(fsep = \"/\", \"out\", \"x\")",
        "  g <- file.path(dir, \"fig2.png\")",
        "  h <- file.path(pbn::folder(\"main\"), \"x\")",
        "  i <- file.path(tempdir(), \"x\")",
        "  j <- other::path(\"a\", \"b\")",
        "  k <- path(\"a\", \"b\")",
        "  return(list(a, b, c, d, e, f, g, h, i, j, k))",
        "}"
      )
    )
    write_lines(
      p$home,
      "adhoc/server.R",
      paste0(
        "pbn::initialize_project(\"v01\", \".\", \"../d\", one_file_home = ",
        "file.path(\"N:\", \"x\"), one_file_folders = c(main = \"N:/d\"))"
      )
    )
    return(p$home)
  }
)

# test-gitexclude.R
fixture(
  "test-gitexclude.R",
  paste(
    "gitexclude_not_tracked fails a tracked path with gitexclude in its",
    "name, in a real git repository (state 3)"
  ),
  function(env) {
    p <- local_project(env = env)
    git_in(p$home, "init", "-q")
    write_lines(p$home, ".gitignore", "*gitexclude*")
    write_lines(p$home, "v01_cache_gitexclude/d/real/sim_0001.qs2", "x")
    write_lines(p$home, "adhoc/notes_gitexclude.txt", "x")
    git_in(p$home, "add", "README.md")
    git_in(p$home, "add", "-f", "v01_cache_gitexclude/d/real/sim_0001.qs2")
    git_in(p$home, "add", "-f", "adhoc/notes_gitexclude.txt")
    return(p$home)
  }
)

# test-rules_ignore.R
fixture(
  "test-rules_ignore.R",
  "ignore covers the folder and nothing whose name starts with it",
  function(env) {
    p <- local_project(env = env)
    write_archive(p$home)
    write_lines(p$home, "archive2/Old.R", "x <- 1")
    write_pbn_yml(p$home, "ignore: [archive/]")
    return(p$home)
  }
)
fixture(
  "test-rules_ignore.R",
  "a tracked gitexclude file in an ignored folder still fails",
  function(env) {
    p <- local_project(env = env)
    writeLines("*gitexclude*", file.path(p$home, ".gitignore"))
    write_lines(p$home, "archive/imp_gitexclude.qs2", "x")
    write_pbn_yml(p$home, "ignore: [archive/]")
    git_in(p$home, "init", "-q")
    git_in(p$home, "add", "-A")
    git_in(p$home, "add", "-f", "archive/imp_gitexclude.qs2")
    write_archive(p$home)
    git_in(p$home, "add", "-A")
    return(p$home)
  }
)

# test-rules_2026_11_19.R
fixture(
  "test-rules_2026_11_19.R",
  paste(
    "frozen_versions_unchanged fails each version but the newest without its",
    "vNN_frozen.md5, also after a delete, with the fix to freeze it"
  ),
  function(env) {
    p <- local_project_19(env = env)
    suppressMessages(add_v02(p$home))
    write_lines(
      p$home,
      "v03_run.R",
      "pbn::initialize_project(version = \"v03\", home = \".\", folders = c(main = \"x\"))"
    )
    write_lines(p$home, "v03_functions/f.R", "f <- function() return(3)")
    cat("\n## v03\n", file = file.path(p$home, "CHANGELOG.md"), append = TRUE)
    unlink(file.path(p$home, "v01_frozen.md5"))
    return(p$home)
  }
)
label_frozen_change <- paste(
  "frozen_versions_unchanged fails a changed, an added and a removed file",
  "of a frozen version, and names each file"
)
frozen_change_project <- function(env) {
  p <- local_project_19(env = env)
  freeze_version("v01", p$home)
  cat("x <- 2\n", file = file.path(p$home, "v01_run.R"), append = TRUE)
  write_lines(p$home, "v01_functions/new.R", "n <- function() return(1)")
  unlink(file.path(p$home, "v01_functions", "double_it.R"))
  return(p)
}
own_helper(
  "test-rules_2026_11_19.R",
  "frozen_change_project",
  frozen_change_project
)
fixture(
  "test-rules_2026_11_19.R",
  paste(label_frozen_change, "(state 1)"),
  function(env) {
    return(frozen_change_project(env)$home)
  }
)
fixture(
  "test-rules_2026_11_19.R",
  paste(label_frozen_change, "(state 3)"),
  function(env) {
    p <- frozen_change_project(env)
    suppressMessages(freeze_version("v01", p$home))
    writeLines(
      c(readLines(file.path(p$home, "v01_frozen.md5")), "not a line"),
      file.path(p$home, "v01_frozen.md5")
    )
    return(p$home)
  }
)
fixture(
  "test-rules_2026_11_19.R",
  paste(
    "frozen_versions_unchanged passes a frozen .R file with CR LF line ends",
    "and the same text, and fails a change of the text (state 2)"
  ),
  function(env) {
    p <- local_project_19(env = env)
    files <- file.path(p$home, c("v01_run.R", "v01_functions/_cfg.R"))
    for (f in files) {
      write_line_ends(f, "\n")
    }
    freeze_version("v01", p$home)
    for (f in files) {
      write_line_ends(f, "\r\n")
    }
    cat("x <- 2\r\n", file = file.path(p$home, "v01_run.R"), append = TRUE)
    return(p$home)
  }
)
fixture(
  "test-rules_2026_11_19.R",
  paste(
    "frozen_versions_unchanged hashes each file that is not .R as its bytes,",
    "so CR LF line ends in a .csv or a .txt fail (state 2)"
  ),
  function(env) {
    p <- local_project_19(env = env)
    files <- c("v01_functions/lookup.csv", "v01_functions/notes.txt")
    write_lines(p$home, files[1], c("code,label", "1,a", "2,b"))
    write_lines(p$home, files[2], c("first line", "second line"))
    for (f in file.path(p$home, files)) {
      write_line_ends(f, "\n")
    }
    freeze_version("v01", p$home)
    for (f in file.path(p$home, files)) {
      write_line_ends(f, "\r\n")
    }
    return(p$home)
  }
)
label_hatches <- paste(
  "no_escape_hatches warns on each call in a run script and a functions",
  "folder, with the file and the line"
)
hatches_project <- function(env) {
  p <- local_project_19(env = env)
  write_lines(
    p$home,
    "v01_functions/hatches.R",
    c(
      "f <- function(x) {",
      "  y <- suppressWarnings(as.numeric(x))",
      "  base::suppressMessages(message(\"a\"))",
      "  z <- try(log(-1), silent = TRUE)",
      "  `tryCatch`(stop(\"b\"), error = function(e) return(NULL))",
      "  withCallingHandlers(warning(\"c\"), warning = function(w) invokeRestart(\"muffleWarning\"))",
      "  return(y)",
      "}"
    )
  )
  cat(
    "r <- tryCatch(1, error = function(e) 2)\n",
    file = file.path(p$home, "v01_run.R"),
    append = TRUE
  )
  return(p)
}
own_helper("test-rules_2026_11_19.R", "hatches_project", hatches_project)
fixture(
  "test-rules_2026_11_19.R",
  paste(label_hatches, "(state 1)"),
  function(env) {
    return(hatches_project(env)$home)
  }
)
fixture(
  "test-rules_2026_11_19.R",
  paste(label_hatches, "(state 2)"),
  function(env) {
    p <- hatches_project(env)
    write_lines(
      p$home,
      "pbn.yml",
      c(
        "extends: house_2026_11_19",
        "allow:",
        "  # The run script needs tryCatch() for a reason that pbn.yml states.",
        "  no_escape_hatches: [v01_run.R]"
      )
    )
    return(p$home)
  }
)
fixture(
  "test-rules_2026_11_19.R",
  paste(
    "no_cross_version_reads fails each string that names another version,",
    "an item of one, or adhoc/, with the file and the line"
  ),
  function(env) {
    p <- local_project_19(env = env)
    add_v02(
      p$home,
      run = c(
        "old <- pbn::read_results(\"v01\")",
        "f <- pbn::folder(\"main\", \"v03_results\")"
      ),
      fun = c(
        "g <- function() {",
        "  source(\"../v01_functions/get_data.R\")",
        "  source(\"..\\\\v01_run.R\")",
        "  readRDS(\"v01_results/real/results.qs2\")",
        "  source(\"adhoc/helpers.R\")",
        "  return(file.path(\"..\", \"v01_cache_gitexclude\"))",
        "}"
      )
    )
    return(p$home)
  }
)

# test-rules_changelog.R
fixture(
  "test-rules_changelog.R",
  paste(
    "changelog_with_code warns on each changed, staged, untracked or deleted",
    "code file when CHANGELOG.md did not change"
  ),
  function(env) {
    p <- local_project_changelog(env = env)
    git_commit_all(p$home)
    cat("x <- 2\n", file = file.path(p$home, "v01_run.R"), append = TRUE)
    cat(
      "# a change\n",
      file = file.path(p$home, "v01_functions", "_cfg.R"),
      append = TRUE
    )
    git_in(p$home, "add", "v01_functions/_cfg.R")
    write_lines(p$home, "v01_functions/new.R", "n <- function() return(1)")
    unlink(file.path(p$home, "v01_functions", "double_it.R"))
    write_lines(p$home, "adhoc/notes.R", "x <- 1")
    return(p$home)
  }
)
fixture(
  "test-rules_changelog.R",
  paste(
    "changelog_with_code reads the project folder only, when it is a folder",
    "inside a git repository (state 1)"
  ),
  function(env) {
    p <- local_project_changelog(env = env)
    withr::local_envvar(
      GIT_CEILING_DIRECTORIES = dirname(p$root),
      .local_envir = env
    )
    git_commit_all(p$root)
    cat("x <- 2\n", file = file.path(p$home, "v01_run.R"), append = TRUE)
    write_lines(p$root, "CHANGELOG.md", "# Another changelog")
    write_lines(p$root, "other_run.R", "x <- 1")
    return(p$home)
  }
)
fixture(
  "test-rules_changelog.R",
  paste(
    "comment_share warns on a run script and a functions file above the",
    "limit, and counts a comment after code"
  ),
  function(env) {
    p <- local_project_changelog(env = env)
    write_lines(
      p$home,
      "v01_functions/explained.R",
      c(
        "# Why this function exists.",
        "f <- function(x) {",
        "  y <- x + 1 # one more",
        "  return(y)",
        "}"
      )
    )
    cat(
      "# a\n# b\n# c\n# d\n# e\n# f\n# g\n# h\n# i\n",
      file = file.path(p$home, "v01_run.R"),
      append = TRUE
    )
    return(p$home)
  }
)
fixture(
  "test-rules_changelog.R",
  paste(
    "comment_share takes a limit from pbn.yml, and stops on a limit that is",
    "not a share (state 2)"
  ),
  function(env) {
    p <- local_project_changelog(env = env)
    write_lines(
      p$home,
      "v01_functions/explained.R",
      c("# Why.", "f <- function() return(1)", "g <- function() return(2)")
    )
    write_lines(
      p$home,
      "pbn.yml",
      c("extends: house_2026_11_19", "rules:", "  comment_share: {limit: 0.2}")
    )
    return(p$home)
  }
)

# test-rules_2026_12_01.R
fixture(
  "test-rules_2026_12_01.R",
  paste(
    "the rules that read each .R file skip an output name in",
    "manuscript/built/vNN/ (state 2)"
  ),
  function(env) {
    p <- local_project_1201(env = env)
    long <- paste0("x", 1:1001, " <- 1")
    write_lines(p$home, file.path(built_1201, "nonum_long.R"), long)
    write_lines(p$home, file.path(built_1201, "long.R"), long)
    return(p$home)
  }
)

# test-rules_2026_12_02.R
fixture(
  "test-rules_2026_12_02.R",
  paste(
    "in resources/, a read_results() of another version, an absolute path",
    "and a citation of a missing figure each fail their rule"
  ),
  function(env) {
    p <- resources_project(env = env)
    setup <- file.path(resources_1202, "_setup.R")
    write_lines(
      p$home,
      setup,
      c("res <- pbn::read_results(\"v00\")", "x <- \"/home/a/x.csv\"")
    )
    write_lines(
      p$home,
      file.path(resources_1202, "manuscript.md"),
      c("# A paper", "", "Figure 1, Figure 2 and Table 1.")
    )
    return(p$home)
  }
)

# test-initialize_project.R
fixture(
  "test-initialize_project.R",
  paste(
    "a functions file over the limit stops the start before org sources a",
    "file, as check_project() fails it"
  ),
  function(env) {
    return(long_file_project(lines_1001, env = env)$home)
  }
)
for (entry in c("v01_functions/long.R", "v01_functions", "v01_functions/")) {
  fixture(
    "test-initialize_project.R",
    if (entry == "v01_functions/long.R") {
      paste(
        "an allow entry on the long file lets the project start, and",
        "check_project() does not fail it"
      )
    } else {
      paste0(
        "an allow entry on the folder of the long file lets the project ",
        "start, with or without a final / (entry ",
        entry,
        ")"
      )
    },
    eval(bquote(function(env) {
      p <- long_file_project(lines_1001, env = env)
      write_pbn_yml(
        p$home,
        "allow:",
        paste0("  loc_per_file: [", .(entry), "]")
      )
      return(p$home)
    }))
  )
}
fixture(
  "test-initialize_project.R",
  paste(
    "a second long file that is not allowed stops the start, and the error",
    "names only that file"
  ),
  function(env) {
    p <- long_file_project(lines_1001, env = env)
    write_lines(
      p$home,
      "v01_functions/long2.R",
      paste0("y", seq_len(1002), " <- 1")
    )
    write_pbn_yml(p$home, "allow:", "  loc_per_file: [v01_functions/long.R]")
    return(p$home)
  }
)
label_level <- paste(
  "the level warn or off lets the project start, and the start uses the",
  "limit of pbn.yml"
)
for (rule_line in c(
  "  loc_per_file: {limit: 59}",
  "  loc_per_file: {limit: 59, level: warn}",
  "  loc_per_file: {limit: 59, level: off}"
)) {
  fixture(
    "test-initialize_project.R",
    paste0(label_level, " (pbn.yml rules:", rule_line, ")"),
    eval(bquote(function(env) {
      p <- long_file_project(paste0("x", seq_len(60), " <- 1"), env = env)
      write_pbn_yml(p$home, "rules:", .(rule_line))
      return(p$home)
    }))
  )
}
fixture(
  "test-initialize_project.R",
  paste(
    "a long file that is one string of 1202 lines stops the start before",
    "org sources a file"
  ),
  function(env) {
    return(string_file_project(env = env)$home)
  }
)
fixture(
  "test-initialize_project.R",
  paste(
    "a long file that is one string of 1202 lines starts when an allow",
    "entry covers it"
  ),
  function(env) {
    p <- string_file_project(env = env)
    write_pbn_yml(p$home, "allow:", "  loc_per_file: [v01_functions/long.R]")
    return(p$home)
  }
)

# test-rules.R
fixture(
  "test-rules.R",
  paste(
    "a file pbn_allow.txt stops with its lines as the YAML of the section",
    "allow, and that YAML gives the same findings (state 3)"
  ),
  function(env) {
    p <- local_project(env = env)
    write_lines(p$home, "adhoc/Notes.txt", "x")
    write_lines(p$home, "notes.txt", "x")
    write_lines(
      p$home,
      "pbn.yml",
      c(
        starter_line(),
        "allow:",
        "  lower_case_names:",
        "    - \"adhoc/Notes.txt\"",
        "  unknown_path:",
        "    - \"notes.txt\"",
        "    - \"a \\\"quoted\\\" name.txt\"",
        "  # These lines of pbn_allow.txt have no TAB, so they allowed nothing:",
        "  # no tab here"
      )
    )
    unlink(file.path(p$home, "manuscript", "manual", "v01_AB.docx"))
    meet_house_2026_12_01(p$home)
    return(p$home)
  }
)
label_off <- paste(
  "off runs no rule and prints OFF, and warn turns each FAIL of a rule into",
  "WARN"
)
fixture("test-rules.R", paste(label_off, "(state 1)"), function(env) {
  p <- local_project(env = env)
  write_lines(p$home, "adhoc/Notes.txt", "x")
  write_lines(p$home, "adhoc/long.R", paste0("x", seq_len(1001), " <- 1"))
  write_pbn_yml(
    p$home,
    "rules:",
    "  lower_case_names: warn",
    "  loc_per_file: off"
  )
  return(p$home)
})
fixture("test-rules.R", paste(label_off, "(state 3)"), function(env) {
  p <- local_project(env = env)
  write_lines(p$home, "adhoc/Notes.txt", "x")
  write_lines(p$home, "adhoc/long.R", paste0("x", seq_len(1001), " <- 1"))
  write_lines(p$home, "notes.txt", "x")
  write_pbn_yml(p$home, "rules:", "  unknown_path: fail")
  return(p$home)
})
fixture(
  "test-rules.R",
  paste(
    "an override merges into the house entry, and each parameter changes",
    "its rule (state 1)"
  ),
  function(env) {
    p <- local_project(env = env)
    write_lines(p$home, "adhoc/branchy.R", branchy_lines("tidy", 16))
    write_lines(p$home, "adhoc/wide.R", branchy_lines("wide", 30))
    write_lines(p$home, "adhoc/short.R", paste0("x", seq_len(41), " <- 1"))
    write_lines(
      p$home,
      "adhoc/early.R",
      c("a <- 1", "assign(\"b\", a)", "c <<- 2")
    )
    write_pbn_yml(
      p$home,
      "rules:",
      "  cyclomatic_complexity: {limit: 25}",
      "  loc_per_file: {limit: 40, level: warn}",
      "  no_local_assign:",
      "    forbid: [\"<<-\"]"
    )
    return(p$home)
  }
)
label_folder_allow <- paste(
  "an allow entry of a folder covers each finding at any depth under it,",
  "written with or without a final /, and not a folder whose name starts",
  "with it"
)
for (entry in c(
  "archive",
  "archive/",
  "archive/Old.R",
  "archive/deep/Er/Data.txt/x"
)) {
  fixture(
    "test-rules.R",
    paste0(label_folder_allow, " (entry ", entry, ")"),
    eval(bquote(function(env) {
      p <- local_project(env = env)
      write_lines(p$home, "archive/Old.R", "x <- 1")
      write_lines(p$home, "archive/deep/Er/Data.txt", "x")
      write_lines(p$home, "archive2/X.txt", "x")
      write_pbn_yml(
        p$home,
        "allow:",
        paste0("  lower_case_names: [", .(entry), "]")
      )
      return(p$home)
    }))
  )
}
label_allow_path <- paste(
  "allow covers a path and each path under it, with or without a final /,",
  "and a stale entry warns"
)
allow_path_project <- function(env) {
  p <- local_project(env = env)
  dir.create(file.path(p$home, "adhoc", "Old"))
  write_lines(p$home, "adhoc/Notes.txt", "x")
  write_lines(p$home, "adhoc/Other.txt", "x")
  return(p)
}
own_helper("test-rules.R", "allow_path_project", allow_path_project)
fixture("test-rules.R", paste(label_allow_path, "(state 1)"), function(env) {
  p <- allow_path_project(env)
  write_pbn_yml(
    p$home,
    "allow:",
    "  lower_case_names:",
    "    - adhoc/Old/",
    "    - adhoc/Notes.txt",
    "    - adhoc",
    "  loc_per_file: [adhoc/gone.R]"
  )
  return(p$home)
})
fixture("test-rules.R", paste(label_allow_path, "(state 2)"), function(env) {
  p <- allow_path_project(env)
  write_pbn_yml(
    p$home,
    "rules:",
    "  loc_per_file: off",
    "allow:",
    "  loc_per_file: [a.R]"
  )
  return(p$home)
})
fixture(
  "test-rules.R",
  "check_project.R ends with status 0 when pbn.yml turns each FAIL into WARN",
  function(env) {
    p <- local_project(env = env)
    write_lines(p$home, "adhoc/Notes.txt", "x")
    write_pbn_yml(p$home, "rules:", "  lower_case_names: warn")
    return(p$home)
  }
)

# test-newest_version_only.R, for each set of pbn.
for (set in pbn_fn("house_sets")()) {
  for (v in c("v01", "v02")) {
    fixture(
      "test-newest_version_only.R",
      if (v == "v01") {
        paste(
          "under",
          set,
          "a fault in the frozen v01 gives no finding of the rules of the",
          "newest version"
        )
      } else {
        paste(
          "under",
          set,
          "the same fault in the newest v02 gives the finding of each rule"
        )
      },
      eval(bquote(function(env) {
        p <- local_two_versions(.(set), env = env)
        write_faults(p$home, .(v), .(if (v == "v01") "v02" else "v01"))
        return(p$home)
      }))
    )
  }
}
fixture(
  "test-newest_version_only.R",
  "a code rule still reads an .R file outside the version folders",
  function(env) {
    p <- local_two_versions(newest_set, env = env)
    write_lines(p$home, "adhoc/x.R", "x <- \"/home/a/x.csv\"")
    return(p$home)
  }
)

# The comparisons ------------------------------------------------------------

# Prints the rows of `want` (pbn) and of `got` (checkit) that the other
# does not have, and the result of all.equal().
show_difference <- function(what, want, got) {
  cat("DIFFERENCE  ", what, "\n", sep = "")
  if (is.data.frame(want) && is.data.frame(got)) {
    key <- function(x) {
      return(do.call(paste, c(unname(as.list(x)), sep = " | ")))
    }
    only_pbn <- setdiff(key(want), key(got))
    only_checkit <- setdiff(key(got), key(want))
    cat("  pbn only:\n", paste0("    ", only_pbn, "\n"), sep = "")
    cat("  checkit only:\n", paste0("    ", only_checkit, "\n"), sep = "")
  } else {
    only_pbn <- setdiff(want, got)
    only_checkit <- setdiff(got, want)
    cat("  pbn only:\n", paste0("    ", only_pbn, "\n"), sep = "")
    cat("  checkit only:\n", paste0("    ", only_checkit, "\n"), sep = "")
  }
  cat(
    "  all.equal: ",
    paste(all.equal(want, got), collapse = "; "),
    "\n",
    sep = ""
  )
  return(invisible(NULL))
}

homes <- character(0)
differences <- 0
direct <- 0
composed_runs <- 0
# The entries of the rules in the newest set, for a rule that the set of a
# fixture does not have or turns off.
newest_set <- pbn_fn("read_house_set")("house_2026_12_02")
red <- stats::setNames(integer(length(moved)), moved)
green <- red
for (i in seq_along(fixtures)) {
  fx <- fixtures[[i]]
  home <- fx$build(globalenv())
  homes <- c(homes, home)
  id <- sprintf("F%02d %s: %s", i, fx$file, fx$label)
  cat(id, "\n", sep = "")
  cfg <- pbn_fn("read_rules")(home)

  for (name in moved) {
    entry <- cfg$rules[[name]]
    if (is.null(entry) || identical(entry$level, "off")) {
      entry <- newest_set[[name]]
    }
    params <- entry[setdiff(names(entry), c("level", "locked"))]
    ignore <- if (isTRUE(entry$locked)) character(0) else cfg$ignore
    want <- do.call(pbn_fn(paste0("rule_", name)), c(list(home), params))
    got <- do.call(
      general[[name]]$fn,
      c(list(home, pbn_scope(home, ignore)), params)
    )
    direct <- direct + 1
    if (!identical(want, got)) {
      differences <- differences + 1
      show_difference(paste0(id, ": rule ", name), want, got)
    }
  }

  report <- pbn_fn("project_report")(home)
  lines <- do.call(checkit::folder_report, c(list(home), checkit_args))
  findings <- do.call(checkit::folder_findings, c(list(home), checkit_args))
  composed_runs <- composed_runs + 2
  if (!identical(as.vector(report), as.vector(lines))) {
    differences <- differences + 1
    show_difference(
      paste0(id, ": composed lines"),
      as.vector(report),
      as.vector(lines)
    )
  }
  if (!identical(attr(report, "findings"), findings)) {
    differences <- differences + 1
    show_difference(
      paste0(id, ": composed findings"),
      attr(report, "findings"),
      findings
    )
  }

  # As expect_rule_red() of pbn: a finding at the level of the rule that is
  # not allowed.
  found <- attr(report, "findings")
  for (name in intersect(moved, names(cfg$rules))) {
    mine <- found$rule == name
    open <- mine &
      found$status == toupper(cfg$rules[[name]]$level) &
      !grepl(" (allowed)", found$detail, fixed = TRUE)
    red[[name]] <- red[[name]] + any(open)
    green[[name]] <- green[[name]] + any(mine & found$status == "PASS")
  }
}

# The withr frame of each fixture is the global environment, so the
# folders live until this line, and each environment variable of a fixture
# goes back to its value before the fixture.
withr::deferred_run(globalenv())
unlink(export, recursive = TRUE)
if (any(dir.exists(homes))) {
  stop("The folders of the fixtures are still there.", call. = FALSE)
}

counts <- data.frame(
  rule = moved,
  fail_or_warn = unname(red),
  pass = unname(green)
)
cat(
  "\nFixtures: ",
  length(fixtures),
  ", direct comparisons: ",
  direct,
  ", composed comparisons: ",
  composed_runs,
  ", differences: ",
  differences,
  "\n",
  sep = ""
)
cat(
  "Per moved rule, the fixtures where pbn gives a FAIL or WARN, and a PASS:\n"
)
print(counts, row.names = FALSE)
uncovered <- counts$rule[counts$fail_or_warn == 0 | counts$pass == 0]
if (length(uncovered) > 0) {
  cat(
    "No FAIL or WARN, or no PASS, for: ",
    paste(uncovered, collapse = ", "),
    "\n",
    sep = ""
  )
}
cat(sprintf("Elapsed: %.1f s\n", proc.time()[["elapsed"]] - started))
ok <- differences == 0 && length(uncovered) == 0
quit(save = "no", status = if (ok) 0L else 1L)
