#' Check the source of an R package
#'
#' `check_package()` runs the static checks of an R package and reports every
#' finding of every check. It does not run the tests or `R CMD check`.
#'
#' @param path The folder of the package.
#' @param max_loc The number of code lines that one code file may hold, as
#'   [loc_per_file()] counts them.
#' @param loc_allowlist The code files that may hold more than `max_loc` lines.
#' @param word_limits Word limits for text files that are not articles. Write
#'   each one as `<path>: <words>`, for example
#'   `"inst/templates/report.md: 900"`.
#' @param max_cyclocomp The cyclomatic complexity that one function may have.
#' @param lint_allowlist The lints to accept. Write each one as
#'   `<path>:<linter>`, for example `"R/plan.R:seq_linter"`.
#' @param undesirable_functions Functions that this package must not call, in
#'   addition to the shared list. Write each one as
#'   `<function>: <what to use instead>`.
#' @param lintr_version,cyclocomp_version The exact versions of lintr and
#'   cyclocomp. Another version can give other lints, so it is a finding.
#' @param base The commit to compare the version with. The default is the default
#'   branch of the remote `origin`.
#' @return A data.frame with one row per finding, invisibly. The column `check`
#'   is the name of the check, and the column `finding` is the text.
#'
#'   When R is not interactive and there is a finding, the function quits R with
#'   status 1, so a script that calls it fails.
#' @details
#' Call it in the folder of the package, or from a terminal:
#'
#' ```
#' Rscript -e 'checkit::check_package()'
#' ```
#'
#' An error in one check is a finding of that check, and the other checks still
#' run. These are the checks:
#'
#' - **Code files**: the package has a code file. A code file is a file in `R/`,
#'   `R/unix/` or `R/windows/` with the extension `.R`, `.r`, `.S`, `.s` or `.q`.
#' - **Version**: when a file of the built package differs from `base`, the
#'   version is higher than that of `base`. The version is a date, `YYYY.M.D` or
#'   `YY.M.D`, in the form that `base` has. The first heading of `NEWS.md` names
#'   it. When you give `base`, the date is at most today in Norway, or one day
#'   after the version of `base` when that is later. This limit is not for a
#'   merge, because the other branch can be further ahead. A change to files in `.Rbuildignore` needs no new
#'   version. A `base` that git cannot read is a finding.
#'   Without `base` and without a remote, the check does nothing.
#' - **Code lines**: no code file holds more than `max_loc` code lines.
#' - **Words**: no article holds more than 2500 words or a table cell of more
#'   than 30 words, as [words_per_file()] counts them. An article is an `.Rmd`
#'   or `.qmd` file in `vignettes/` whose name does not start with `_`. No
#'   argument changes these two limits.
#' - **Lint**: lintr finds nothing in the code files with a fixed list of
#'   linters. The complexity of an R6 class is that of each method on its own. A
#'   `.lintr` file in the package has no effect.
#' - **Documented functions**: each `package::function` in `README.md`,
#'   `index.md`, the `.Rmd` files of `vignettes/` and the code files exists. The
#'   check reads this package and its sibling packages. It gets the siblings
#'   from GitHub.
#' - **pkgdown configuration**: `pkgdown::check_pkgdown()` finds no problem. The
#'   check installs pkgdown and the packages of the field
#'   `Config/Needs/website` in a temporary library.
#'
#' The checks need the packages lintr, xml2 and pak, the programs pandoc and
#' git, and a connection to the internet.
#' @section Allow an exception:
#' Name the file in `loc_allowlist`, or the file and the linter in
#' `lint_allowlist`. Each argument takes a character vector, or one string with
#' one entry per line. Each path starts at the folder of the package.
#'
#' ```
#' checkit::check_package(
#'   loc_allowlist = "R/long.R",
#'   lint_allowlist = c("R/plan.R:seq_linter", "R/plan.R:return_linter")
#' )
#' ```
#'
#' An entry is itself a finding when it does not have the correct form, when it
#' names no code file, and when it accepts no lint. An entry of `loc_allowlist`
#' stays valid when its file is no longer above the limit.
#' @examples
#' \dontrun{
#' # Needs the internet
#' checkit::check_package("path/to/package")
#' }
#' @family package checks
#' @seealso [check_folder()], which checks a project folder.
#' @export
check_package <- function(
  path = ".",
  max_loc = 1000,
  loc_allowlist = character(),
  word_limits = character(),
  max_cyclocomp = 15,
  lint_allowlist = character(),
  undesirable_functions = character(),
  lintr_version = "3.4.0",
  cyclocomp_version = "1.1.2",
  base = NULL
) {
  # Each check reads and reports paths that start at the package folder.
  withr::local_dir(path)
  files <- character()
  checks <- list(
    "Code files" = function() {
      files <<- package_code_files()
      cat("Selected ", length(files), " code files.\n", sep = "")
      return(character())
    },
    "Version" = function() {
      return(check_version(base))
    },
    "Code lines" = function() {
      stop_without_files(files)
      return(check_code_lines(files, max_loc, entries_of(loc_allowlist)))
    },
    "Words" = function() {
      return(check_words(entries_of(word_limits)))
    },
    "Lint" = function() {
      stop_without_files(files)
      check_versions(c(lintr = lintr_version, cyclocomp = cyclocomp_version))
      return(check_lint(
        files,
        max_cyclocomp,
        entries_of(lint_allowlist),
        entries_of(undesirable_functions)
      ))
    },
    "Documented functions" = function() {
      return(check_documented_functions(files))
    },
    "pkgdown configuration" = check_pkgdown_config
  )
  found <- do.call(rbind, lapply(names(checks), run_check, checks = checks))
  cat("\n", nrow(found), " findings.\n", sep = "")
  if (nrow(found) > 0 && !interactive()) {
    quit_r(1)
  }
  return(invisible(found))
}

# Without a selection, a check of the code looks at nothing, so it MUST NOT pass.
stop_without_files <- function(files) {
  if (length(files) == 0) {
    stop("There is no code file to check.", call. = FALSE)
  }
  return(invisible(NULL))
}

# Runs one check, prints its result and returns its findings. An error of the
# check is a finding.
run_check <- function(name, checks) {
  cat("\n", name, "\n", sep = "")
  faults <- tryCatch(checks[[name]](), error = conditionMessage)
  cat(paste0("  ", faults, "\n", recycle0 = TRUE), sep = "")
  cat(if (length(faults) > 0) "FAIL" else "PASS", "\n", sep = "")
  return(data.frame(
    check = rep(name, length(faults)),
    finding = as.character(faults),
    stringsAsFactors = FALSE
  ))
}

# The entries of an argument: a character vector, or one string with one entry
# per line, as a GitHub workflow gives it.
entries_of <- function(x) {
  x <- trimws(unlist(strsplit(as.character(x), "\n", fixed = TRUE)))
  return(x[nzchar(x)])
}

# The code files of the package in the working directory. Each check of the code
# uses this one list, so two checks cannot read different files.
package_code_files <- function() {
  # R collates every file in R/ whose extension is in
  # tools:::.make_file_exts("code").
  code_exts <- c("R", "r", "S", "s", "q")

  # Stop if a future R adds a sixth, rather than check fewer files than R loads.
  tools_ns <- asNamespace("tools")
  if (exists(".make_file_exts", envir = tools_ns, inherits = FALSE)) {
    r_exts <- get(".make_file_exts", envir = tools_ns)("code")
    if (!setequal(r_exts, code_exts)) {
      stop(
        "R collates these code extensions: ",
        paste(r_exts, collapse = " "),
        "\nThis check reads: ",
        paste(code_exts, collapse = " "),
        "\nUpdate code_exts in checkit.",
        call. = FALSE
      )
    }
  }

  # grep() over the listing, never a glob. On a case-insensitive file system
  # foo.r matches "R/*.R", so a union of five globs counts one file five times.
  pattern <- paste0("\\.(", paste(code_exts, collapse = "|"), ")$")

  # R collates these three directories and no others, so do not recurse. Read
  # both OS directories on each platform, as R CMD check does.
  files <- character()
  for (d in c("R", "R/unix", "R/windows")) {
    found <- grep(pattern, list.files(d, all.files = FALSE), value = TRUE)
    files <- c(files, file.path(d, found))
  }

  # A selection that matches nothing must fail, not pass as compliance.
  if (length(files) == 0) {
    stop(
      "Found no code file in R/ with an extension R collates (",
      paste0(".", code_exts, collapse = ", "),
      "), so there is no code to check.",
      call. = FALSE
    )
  }
  return(sort(files))
}

# The findings on the code lines of the files `files`.
check_code_lines <- function(files, max_loc, allowlist) {
  limit <- suppressWarnings(as.numeric(max_loc))
  if (length(limit) != 1 || is.na(limit)) {
    stop("max_loc must be one number. It arrived as: ", max_loc, call. = FALSE)
  }
  stale <- setdiff(allowlist, files)
  faults <- paste0(
    "loc_allowlist: ",
    stale,
    " names no code file. Remove it.",
    recycle0 = TRUE
  )
  most <- 0L
  for (f in files) {
    n <- tryCatch(loc_per_file(f), error = conditionMessage)
    if (is.character(n)) {
      faults <- c(faults, n)
      next
    }
    most <- max(most, n)
    if (n > limit && !f %in% allowlist) {
      faults <- c(
        faults,
        paste0(
          f,
          ": ",
          n,
          " code lines, and the limit is ",
          limit,
          ". Split it, or add it to loc_allowlist."
        )
      )
    }
  }
  cat("The longest file has ", most, " code lines.\n", sep = "")
  return(faults)
}

# The findings on the words of the articles, and of the files that the entries
# of word_limits name. The limits of an article are the same for every package,
# so no argument changes them.
check_words <- function(entries) {
  # Print 100000, not 1e+05.
  withr::local_options(scipen = 100)

  # pkgdown builds no page from a file whose name starts with "_".
  articles <- list.files(
    "vignettes",
    "\\.(Rmd|qmd)$",
    all.files = TRUE,
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
  articles <- articles[!startsWith(basename(articles), "_")]
  if (length(articles) == 0) {
    cat(
      "This package has no articles: no .Rmd or .qmd file in vignettes/.\n"
    )
  }

  path <- trimws(sub(":[^:]*$", "", entries))
  full_path <- normalizePath(path, mustWork = FALSE)
  wrong <- rep(NA_character_, length(entries))
  wrong[duplicated(full_path)] <- "names a file that has an entry already"
  wrong[full_path %in% normalizePath(articles, mustWork = FALSE)] <-
    "names an article, and the limits of an article are fixed"
  wrong[!file.exists(path) | dir.exists(path)] <- "names no file"
  wrong[!grepl("^.+:\\s*[0-9]+$", entries)] <-
    "is not <path>: <words> with a whole number"
  use <- is.na(wrong)

  return(c(
    paste0("word_limits: \"", entries, "\" ", wrong, recycle0 = TRUE)[!use],
    unlist(lapply(articles, check_words_file, 2500, 30)),
    unlist(lapply(which(use), function(i) {
      limit <- as.numeric(sub("^.*:", "", entries[i]))
      return(check_words_file(path[i], limit, Inf))
    }))
  ))
}

# The findings on the words of one file. An error of the counter is a finding,
# so the other files are still checked.
check_words_file <- function(file, limit, cell_limit) {
  n <- tryCatch(
    words_per_file(file, max_cell_words = cell_limit),
    error = conditionMessage
  )
  if (is.character(n)) {
    return(paste0(file, ": ", n))
  }
  cat(file, ": ", n, " words\n", sep = "")
  cells <- attr(n, "long_cells")
  return(c(
    if (n > limit) {
      paste0(file, ": ", n, " words, and the limit is ", limit)
    },
    paste0(
      file,
      ": a table cell of ",
      cells$words,
      " words, and the limit is ",
      cell_limit,
      ". It starts with: ",
      cells$text,
      recycle0 = TRUE
    )
  ))
}

# The error of pkgdown::check_pkgdown(), or nothing. pkgdown gets a library and
# an R process of its own, so it cannot change the versions of the other checks.
check_pkgdown_config <- function() {
  lib <- withr::local_tempdir("checkit_pkgdown_")
  website <- read.dcf("DESCRIPTION", "Config/Needs/website")[[1]]
  website <- if (is.na(website)) NULL else trimws(strsplit(website, ",")[[1]])
  install_pkgdown(website, lib)
  script <- withr::local_tempfile(fileext = ".R")
  writeLines(
    c(
      sprintf(".libPaths(c(%s, .libPaths()))", deparse(lib)),
      "tryCatch(pkgdown::check_pkgdown('.'), error = function(e) {",
      "  writeLines(conditionMessage(e))",
      "  quit(status = 1)",
      "})"
    ),
    script
  )
  out <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script)),
    stdout = TRUE,
    stderr = FALSE
  ))
  if (is.null(attr(out, "status"))) {
    return(character())
  }
  return(paste(
    c("pkgdown::check_pkgdown() stopped:", out),
    collapse = "\n  "
  ))
}

install_pkgdown <- function(website, lib) {
  suppressMessages(pak::pak(c("any::pkgdown", website), lib = lib, ask = FALSE))
  return(invisible(lib))
}
