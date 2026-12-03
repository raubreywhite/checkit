# Test projects for the tests of general_rules(). Each project has a
# checkit.yml of the test set checkit_2026_01_01 and a folder R/, and the
# test scope gives the .R files under R/ as files$code, files$scripts and
# files$scripts_sorted.

general_set <- c(
  "loc_per_file:",
  "  level: fail",
  "  limit: 5",
  "cyclomatic_complexity:",
  "  level: fail",
  "  limit: 3",
  "comment_share:",
  "  level: warn",
  "  limit: 0.25",
  "no_environment_variables: fail",
  "no_local_assign:",
  "  level: fail",
  "  forbid:",
  "    - local()",
  "    - assign()",
  "    - \"<<-\"",
  "no_escape_hatches: warn",
  "no_absolute_paths: fail"
)

general_scope <- function(path, ignore) {
  entries <- folder_entries(path, ignore)
  code <- entries[
    grepl("^R/.*\\.R$", entries) & !dir.exists(file.path(path, entries))
  ]
  return(list(
    entries = entries,
    code = code,
    scripts = code,
    scripts_sorted = sort(code, method = "radix")
  ))
}

# A project with R/ok.R, which passes each general rule, and the files
# `files`, a named list of the lines of each file under R/. Returns the
# folder of the project.
general_project <- function(files = list(), env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  sets <- file.path(home, "sets")
  dir.create(sets)
  writeLines(general_set, file.path(sets, "checkit_2026_01_01.yml"))
  writeLines("extends: checkit_2026_01_01", file.path(home, "checkit.yml"))
  dir.create(file.path(home, "R"))
  writeLines("x <- 1", file.path(home, "R", "ok.R"))
  for (f in names(files)) {
    writeLines(files[[f]], file.path(home, "R", f))
  }
  return(home)
}

# The findings of the general rules, or of `rules`, for the project `home`.
general_findings <- function(home, rules = general_rules()) {
  return(folder_findings(
    home,
    rules = rules,
    sets = file.path(home, "sets"),
    scope = general_scope
  ))
}

# The rows of the rule `rule` of `found`, as "<status> <path> <detail>".
rule_lines <- function(found, rule) {
  rows <- found[found$rule == rule, , drop = FALSE]
  return(paste(rows$status, rows$path, rows$detail))
}

# The project `home` with the lines `lines` of its checkit.yml after the line
# of extends.
write_checkit_yml <- function(home, lines) {
  writeLines(
    c("extends: checkit_2026_01_01", lines),
    file.path(home, "checkit.yml")
  )
  return(invisible(home))
}
