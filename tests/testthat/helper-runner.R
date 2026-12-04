# Test rules, test rule sets and small projects for the tests of the runner
# and the config reader. The texts of the config messages are those of pbn
# 2026.12.20, so that each error gives the text that pbn gives.

pbn_messages <- list(
  program = "pbn",
  version = "2026.12.20",
  check_function = "check_project()",
  help = "?check_project",
  starter_line = "extends: house_2026_12_02"
)

house_pattern <- "^house_([0-9]{4})_([0-9]{2})_([0-9]{2})$"

house_line <- "extends: house_2026_11_17"

results_reason <- paste(
  "It keeps data for each person out of the results files that git tracks."
)

gitexclude_reason <- "It keeps the files with data for each person out of git."

pbn_reserved_rules <- c(
  no_row_per_person = paste0(
    "is a rule of check_results(), which the rule results_contract runs. ",
    "results_contract is locked, and pbn.yml cannot change it. ",
    results_reason
  )
)

# The names that an entry of ignore MUST NOT match. From house_2026_11_19,
# the frozen manifest is one of them, and house_2026_11_19 is the floor, as
# pbn's parse_ignore() does.
pbn_reserved_ignore <- function(set) {
  if (!set_is_from(set, "house_2026_11_19", house_pattern)) {
    set <- "house_2026_11_19"
  }
  return(c(
    "^v[0-9]{2}_run\\.R$",
    "^v[0-9]{2}_functions$",
    "^manuscript$",
    "^adhoc$",
    "^README\\.md$",
    "^pbn\\.yml$",
    "^\\.git$",
    if (set_is_from(set, "house_2026_11_19", house_pattern)) {
      "^v[0-9]{2}_frozen\\.md5$"
    }
  ))
}

local_assign_known <- c(
  "local()",
  "assign()",
  "delayedAssign()",
  "assignInNamespace()",
  "assignInMyNamespace()",
  "<<-",
  "->>"
)

set_2026_11_17 <- c(
  "lower_case_names: fail",
  "results_contract:",
  "  level: fail",
  "  locked: true",
  "gitexclude_not_tracked:",
  "  level: fail",
  "  locked: true",
  "loc_per_file:",
  "  level: fail",
  "  limit: 1000",
  "cyclomatic_complexity:",
  "  level: fail",
  "  limit: 15",
  "no_local_assign:",
  "  level: fail",
  "  forbid:",
  "    - local()",
  "    - assign()",
  "    - delayedAssign()",
  "    - assignInNamespace()",
  "    - assignInMyNamespace()",
  "    - \"<<-\"",
  "    - \"->>\"",
  "r_parses: fail",
  "unknown_path: warn"
)

set_2026_11_19 <- c(
  set_2026_11_17,
  "comment_share:",
  "  level: fail",
  "  limit: 0.25"
)

# A folder of two rule sets, house_2026_11_17 and house_2026_11_19, and a
# file that is not a set.
local_sets <- function(env = parent.frame()) {
  sets <- withr::local_tempdir(.local_envir = env)
  writeLines(set_2026_11_17, file.path(sets, "house_2026_11_17.yml"))
  writeLines(set_2026_11_19, file.path(sets, "house_2026_11_19.yml"))
  writeLines("x: fail", file.path(sets, "notes.yml"))
  return(sets)
}

no_findings <- function() {
  return(finding_rows(character(0), character(0), character(0), character(0)))
}

# The files of the entries `entries` of `path` that end in .R.
r_files <- function(path, entries) {
  return(entries[
    grepl("\\.R$", entries) & !dir.exists(file.path(path, entries))
  ])
}

count_params <- function(entry, name, config) {
  entry$limit <- check_count_param(
    entry$limit,
    paste0(config, ": rules: ", name)
  )
  return(entry)
}

# A test rule named `name`: a FAIL for each path of files$entries with a
# capital letter in its name, other than R and README.md.
capital_name_rule <- function(name) {
  return(rule(
    function(path, files) {
      names <- sub("\\.R$", "", basename(files$entries))
      bad <- files$entries[
        grepl("[A-Z]", names) & !names %in% c("R", "README.md")
      ]
      return(finding_rows(
        name,
        "FAIL",
        bad,
        paste0(bad, ": a capital letter in the name", recycle0 = TRUE)
      ))
    },
    "no capital letter in a name",
    "rename it in lower case"
  ))
}

# A test rule named `name` with the parameter `limit`: a FAIL for each .R
# file of files$entries with more than `limit` lines.
line_limit_rule <- function(name) {
  return(rule(
    function(path, files, limit) {
      r <- r_files(path, files$entries)
      n <- vapply(
        file.path(path, r),
        function(f) return(length(readLines(f, warn = FALSE))),
        integer(1)
      )
      bad <- n > limit
      return(finding_rows(
        name,
        "FAIL",
        r[bad],
        paste0(r[bad], ": ", n[bad], " lines", recycle0 = TRUE)
      ))
    },
    function(entry) {
      return(paste("no .R file has more than", entry$limit, "lines"))
    },
    function(detail) return(paste0("split ", sub(":.*$", "", detail))),
    check_params = count_params
  ))
}

# The registry of the tests of the red and green helpers. Its rule names
# are those of no rule of general_rules(), so that the records of these
# tests cannot stand in for a missing test of a general rule.
helper_rules <- function() {
  return(list(
    demo_capital_names = capital_name_rule("demo_capital_names"),
    demo_line_limit = line_limit_rule("demo_line_limit")
  ))
}

# The set house_2026_11_17 of helper_rules(), for local_project().
helper_set <- c(
  "demo_capital_names: fail",
  "demo_line_limit:",
  "  level: fail",
  "  limit: 1000"
)

# The registry of the tests. The rules carry the names of pbn's rules, so
# that the config errors name the same rules as pbn's tests.
test_rules <- function() {
  return(list(
    lower_case_names = capital_name_rule("lower_case_names"),
    results_contract = rule(
      function(path, files) return(no_findings()),
      "every results file passes",
      "fix the results",
      locked_reason = results_reason
    ),
    gitexclude_not_tracked = rule(
      function(path, files) {
        bad <- files$entries[grepl("gitexclude", files$entries)]
        return(finding_rows(
          "gitexclude_not_tracked",
          "FAIL",
          bad,
          paste0(bad, ": the rules read it", recycle0 = TRUE)
        ))
      },
      "no path with gitexclude in its name",
      "remove it from git",
      locked_reason = gitexclude_reason
    ),
    loc_per_file = line_limit_rule("loc_per_file"),
    cyclomatic_complexity = rule(
      function(path, files, limit) return(no_findings()),
      function(entry) {
        return(paste("no function scores above", entry$limit))
      },
      "split the function",
      check_params = count_params
    ),
    no_local_assign = rule(
      function(path, files, forbid) {
        r <- r_files(path, files$entries)
        out <- list()
        for (f in r) {
          text <- paste(readLines(file.path(path, f)), collapse = "\n")
          for (construct in forbid) {
            call <- sub("()", "(", construct, fixed = TRUE)
            if (grepl(call, text, fixed = TRUE)) {
              out[[length(out) + 1]] <- finding_rows(
                "no_local_assign",
                "FAIL",
                f,
                paste0(f, ": uses ", construct)
              )
            }
          }
        }
        return(bind_findings(out))
      },
      function(entry) {
        return(paste("no .R file uses", paste(entry$forbid, collapse = " ")))
      },
      "assign at the line of the object",
      check_params = function(entry, name, config) {
        entry$forbid <- check_forbid_param(
          entry$forbid,
          paste0(config, ": rules: ", name),
          local_assign_known
        )
        return(entry)
      }
    ),
    r_parses = rule(
      function(path, files) {
        r <- r_files(path, files$entries)
        bad <- r[vapply(
          file.path(path, r),
          function(f) {
            return(is.null(tryCatch(parse(f), error = function(e) NULL)))
          },
          logical(1)
        )]
        return(finding_rows(
          "r_parses",
          "FAIL",
          bad,
          paste0(bad, ": R cannot parse it", recycle0 = TRUE)
        ))
      },
      "R parses every .R file",
      "never this fix"
    ),
    unknown_path = rule(
      function(path, files, set) {
        top <- unique(sub("/.*$", "", files$entries))
        bad <- setdiff(top, c("pbn.yml", "R", "README.md"))
        return(finding_rows(
          "unknown_path",
          "WARN",
          bad,
          paste0(
            bad,
            ": the layout of ",
            set,
            " does not name it",
            recycle0 = TRUE
          )
        ))
      },
      "the layout names each top-level path",
      "move it"
    ),
    comment_share = rule(
      function(path, files, limit) return(no_findings()),
      "enough comments",
      "add comments",
      check_params = function(entry, name, config) {
        entry$limit <- check_share_param(
          entry$limit,
          paste0(config, ": rules: ", name)
        )
        return(entry)
      }
    ),
    in_no_set = rule(
      function(path, files) stop("in_no_set ran"),
      "never",
      "never"
    )
  ))
}

test_scope <- function(path, ignore) {
  return(list(entries = folder_entries(path, ignore)))
}

# A project with a pbn.yml of house_2026_11_17, an .R file and a README.md
# that pass every test rule. Returns a list with `home` and `sets`.
local_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(home, "R"))
  writeLines("x <- 1", file.path(home, "R", "ok.R"))
  writeLines("# A fake project", file.path(home, "README.md"))
  writeLines(house_line, file.path(home, "pbn.yml"))
  return(list(home = home, sets = local_sets(env)))
}

write_pbn_yml <- function(home, ...) {
  writeLines(c(house_line, ...), file.path(home, "pbn.yml"))
  return(invisible(home))
}

write_lines <- function(home, file, lines) {
  dir.create(
    dirname(file.path(home, file)),
    recursive = TRUE,
    showWarnings = FALSE
  )
  writeLines(lines, file.path(home, file))
  return(invisible(home))
}

# The arguments of the runner for the project `p`, as pbn passes them.
pbn_args <- function(p, rules = test_rules()) {
  return(list(
    path = p$home,
    config = "pbn.yml",
    rules = rules,
    sets = p$sets,
    scope = test_scope,
    messages = pbn_messages,
    set_pattern = house_pattern,
    reserved_ignore = pbn_reserved_ignore,
    reserved_rules = pbn_reserved_rules
  ))
}

run_findings <- function(p, rules = test_rules()) {
  return(do.call(folder_findings, pbn_args(p, rules)))
}

run_report <- function(p, rules = test_rules()) {
  return(do.call(folder_report, pbn_args(p, rules)))
}

# The message of the error of the runner on the project `p` when its
# pbn.yml holds the lines `lines`.
config_error <- function(p, lines) {
  writeLines(lines, file.path(p$home, "pbn.yml"))
  err <- tryCatch(run_findings(p), error = function(e) return(e))
  if (!inherits(err, "error")) {
    stop("the runner did not stop")
  }
  return(conditionMessage(err))
}

# `detail` with the fix `fix`, as add_fix() writes it.
with_fix <- function(detail, fix) {
  return(paste0(detail, ". Fix: ", fix, "."))
}

# A regular expression that matches the text `x` exactly, and nothing else.
exact_regexp <- function(x) {
  return(paste0("^", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x), "$"))
}

# The detail of the SKIP of skip_rule().
skip_detail <- "R/ok.R: no source to check"

# A test rule named `name` that gives one SKIP on R/ok.R. Its fix is never
# added to a SKIP.
skip_rule <- function(name) {
  return(rule(
    function(path, files) {
      return(finding_rows(name, "SKIP", "R/ok.R", skip_detail))
    },
    "never this pass",
    "never this fix"
  ))
}

# The registry of test_rules(), with the rule unknown_path replaced by a
# rule that gives one SKIP.
skip_rules <- function() {
  rules <- test_rules()
  rules$unknown_path <- skip_rule("unknown_path")
  return(rules)
}
