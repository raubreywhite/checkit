#' Print the rules that check a project
#'
#' `rules()` prints each rule of the set that the config file of `home`
#' extends, in the order of the registry `rules`. It runs no rule and reads
#' no other file of the project.
#'
#' The first line is the line of the rules of [check_folder()]. Then, for
#' each rule, `rules()` prints these items:
#' - the name, and the level after the changes of the config file;
#' - `needs`: the text of the PASS line;
#' - `parameters`: the parameters, for a rule that has them;
#' - `fix`: the fix of a finding.
#'
#' When the fix is a function of the detail of a finding, `rules()` calls it
#' with the detail `""` and shows the text it returns.
#'
#' @inheritParams folder_findings
#' @param home The top folder of the project. The default `"."` is the
#'   working directory.
#' @returns A data.frame, invisibly, with one row for each rule and the
#'   columns `rule`, `level`, `needs`, `fix` and `parameters`. `parameters`
#'   is `""` for a rule without parameters. A set with no rule of the
#'   registry gives zero rows.
#' @examples
#' home <- file.path(tempdir(), "checkit_rules_example")
#' dir.create(file.path(home, "rules"), recursive = TRUE)
#' writeLines(
#'   c("no_capitals:", "  level: warn", "  max: 3"),
#'   file.path(home, "rules", "demo_2026_01_01.yml")
#' )
#' writeLines("extends: demo_2026_01_01", file.path(home, "demo.yml"))
#' no_capitals <- checkit::rule(
#'   fn = function(path, files, max) {
#'     return(data.frame(
#'       rule = character(0),
#'       status = character(0),
#'       path = character(0),
#'       detail = character(0)
#'     ))
#'   },
#'   pass_detail = "no capital letter in a name",
#'   fix = "rename it in lower case"
#' )
#' checkit::rules(
#'   home,
#'   config = "demo.yml",
#'   rules = list(no_capitals = no_capitals),
#'   sets = file.path(home, "rules"),
#'   set_pattern = "^demo_([0-9]{4})_([0-9]{2})_([0-9]{2})$"
#' )
#' unlink(home, recursive = TRUE)
#' @family runner
#' @export
rules <- function(
  home = ".",
  config = "checkit.yml",
  rules = general_rules(),
  sets = system.file("rules", package = "checkit"),
  messages = checkit_messages(),
  set_pattern = "^checkit_([0-9]{4})_([0-9]{2})_([0-9]{2})$",
  reserved_ignore = function(set) character(0),
  reserved_rules = character(0)
) {
  cx <- run_context(
    config,
    rules,
    sets,
    function(path, ignore) return(list()),
    messages,
    set_pattern,
    reserved_ignore,
    reserved_rules
  )
  if (!dir.exists(home)) {
    stop("The project folder does not exist: ", home, call. = FALSE)
  }
  parsed <- read_config(home, cx)
  table <- rules_table(parsed, cx$rules)
  lines <- c(
    rules_line(parsed, cx$config),
    paste0(
      "\n",
      table$rule,
      " (",
      toupper(table$level),
      ")\n  needs: ",
      table$needs,
      ifelse(
        nzchar(table$parameters),
        paste0("\n  parameters: ", table$parameters),
        ""
      ),
      "\n  fix: ",
      table$fix,
      recycle0 = TRUE
    )
  )
  cat(lines, sep = "\n")
  return(invisible(table))
}

# The table of rules(): one row for each rule of the config `config` of
# read_config() that the registry `registry` has, in the order of the
# registry. `needs` is the PASS detail of the rule() entry, and `fix` its
# fix, a function of the detail called with "".
rules_table <- function(config, registry) {
  names <- intersect(names(registry), names(config$rules))
  rows <- lapply(names, function(name) {
    entry <- config$rules[[name]]
    def <- registry[[name]]
    params <- entry[setdiff(names(entry), c("level", "locked"))]
    needs <- def$pass_detail
    fix <- def$fix
    return(data.frame(
      rule = name,
      level = as.character(entry$level),
      needs = if (is.function(needs)) needs(entry) else needs,
      fix = if (is.function(fix)) fix("") else fix,
      parameters = paste0(
        names(params),
        ": ",
        vapply(
          params,
          function(x) return(paste(as.character(x), collapse = ", ")),
          character(1)
        ),
        collapse = "; ",
        recycle0 = TRUE
      )
    ))
  })
  if (length(rows) == 0) {
    return(data.frame(
      rule = character(0),
      level = character(0),
      needs = character(0),
      fix = character(0),
      parameters = character(0)
    ))
  }
  return(do.call(rbind, rows))
}
