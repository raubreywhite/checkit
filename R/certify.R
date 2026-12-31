#' Check a package on this computer, so that GitHub can skip R CMD check
#'
#' `certify()` runs the static checks and `R CMD check` on the last commit of a
#' package. When all pass, it writes a git note on that commit.
#'
#' @param path The folder of the package, which is the top folder of its git
#'   repository.
#' @param strict_numbers If `TRUE`, the tests run once more with the arithmetic
#'   of an older processor (`OPENBLAS_CORETYPE=Prescott`). A test that is too
#'   strict about rounding then fails. This has an effect only when R uses
#'   OpenBLAS.
#' @return The SHA of the commit, invisibly. When a check fails, the function
#'   stops with an error and writes no note.
#' @details
#' The function checks the commit, not the files in your folder. When a file
#' has a change without a commit, it tells you that the change is not certified,
#' and it continues.
#'
#' These are the steps, each with the inputs that the package gives to the
#' shared workflow:
#'
#' 1. [check_package()].
#' 2. The dependencies that the package declares go into an empty library.
#' 3. `R CMD check` runs with that library, the packages that come with R, and an
#'    empty home folder. A note, a warning or an error is a failure.
#'
#' The function needs what [check_package()] needs. checkit must come from
#' GitHub, because the note names its commit.
#' @section How to use it:
#' **Install the hook.** These commands copy it to `~/.git-hooks`. It then runs
#' for every repository when that is the shared hook folder of git
#' (`git config --global core.hooksPath ~/.git-hooks`). Copy it again after an
#' update of checkit.
#'
#' ```
#' hook=$(Rscript -e 'cat(system.file("hooks/pre-push", package = "checkit"))')
#' install -m 755 "$hook" ~/.git-hooks/pre-push
#' ```
#'
#' **Push.** Use `git push` as before. The hook runs [check_package()] on the
#' last commit of each branch or tag that you push, and a finding stops the
#' push. `git push --no-verify` pushes without the hook. The hook does nothing
#' in a repository that does not call the shared workflow. Without the internet
#' or checkit it tells you so, and the push continues.
#'
#' **Certified push.** Commit, certify, then push:
#'
#' ```
#' Rscript -e 'pak::pak("raubreywhite/checkit")'
#' Rscript -e 'checkit::certify()'
#' git push
#' ```
#'
#' With `git config --global checkit.certify true`, the hook calls `certify()`
#' itself for the commit that is checked out. A failed check stops the push. When
#' the computer cannot certify, for example without a system package, the push
#' continues and GitHub runs every check. GitHub closes a push over SSH when
#' nothing comes for 6 minutes, so add `ServerAliveInterval 30` for the host
#' github.com to `~/.ssh/config`.
#'
#' The hook pushes the note with the commit. GitHub then skips `R-CMD-check`. It
#' always runs `static-checks`, with the version check, and it builds the
#' website. It skips `R-CMD-check` only when all of these are true:
#'
#' - The note is on the commit that you push, and names that commit. An amended
#'   or rebased commit needs a new note. A note that git combined from two notes
#'   does not count.
#' - The note names the commit of checkit that the workflow uses.
#' - The event is a push, and `raubreywhite` is the one who pushes.
#'
#' **What a collaborator sees.** Nothing changes: GitHub runs every check for
#' their pushes and for every pull request. A certified push shows `R-CMD-check`
#' as skipped, and the summary of the job `static-checks` shows the note.
#' `git fetch origin refs/notes/checkit:refs/notes/checkit` gets the notes, and
#' `git notes --ref=checkit show` prints that of the last commit.
#' @examples
#' \dontrun{
#' # Needs the internet, and writes a git note
#' checkit::certify()
#' }
#' @family package checks
#' @export
certify <- function(path = ".", strict_numbers = FALSE) {
  revision <- checkit_revision()
  path <- normalizePath(path)
  git_dir <- git("-C", path, "rev-parse", "--absolute-git-dir")
  sha <- git("-C", path, "rev-parse", "HEAD")
  changed <- git("-C", path, "status", "--porcelain")
  if (length(changed) > 0) {
    message(
      "These changes have no commit, so they are not certified:\n",
      paste(changed, collapse = "\n")
    )
  }

  main <- withr::with_dir(path, find_base(NULL))
  dir <- withr::local_tempdir("checkit_commit_")
  export_commit(git_dir, sha, dir, main)
  inputs <- workflow_inputs(dir)
  if (is.null(inputs)) {
    stop("This package does not call the shared workflow.", call. = FALSE)
  }
  if (NROW(check_with_inputs(dir, inputs)) > 0) {
    stop("check_package() has findings, so there is no note.", call. = FALSE)
  }

  stop_without_system_packages(inputs[["system-packages"]])
  repos <- workflow_repos(inputs)
  lib <- withr::local_tempdir("checkit_library_")
  install_dependencies(dir, lib, repos, inputs[["extra-packages"]])
  run_r_cmd_check(dir, lib, repos)
  if (strict_numbers) {
    run_r_cmd_check(
      dir,
      lib,
      repos,
      args = c("--no-examples", "--ignore-vignettes"),
      env = c(OPENBLAS_CORETYPE = "Prescott")
    )
  }

  note <- withr::local_tempfile(
    lines = c(
      paste("commit:", sha),
      paste("checkit:", revision),
      paste("R:", getRversion()),
      paste("date:", Sys.Date())
    )
  )
  git(
    paste0("--git-dir=", git_dir),
    c("notes", "--ref=checkit", "add", "--force", "--file", note, sha)
  )
  message("Certified ", sha, " with checkit ", revision, ".")
  return(invisible(sha))
}

# certify() for the pre-push hook. When this computer cannot do it, R ends with
# status 3, and the push continues without a note. A failed check is an error.
certify_push <- function(path) {
  problem <- tryCatch(
    {
      stop_with_old_checkit()
      certify(path)
      NULL
    },
    checkit_cannot_certify = conditionMessage
  )
  if (!is.null(problem)) {
    message(problem, "\nSo there is no note. GitHub checks this push.")
    quit_r(3)
  }
  return(invisible(NULL))
}

# GitHub accepts a note of the checkit that the workflow uses only.
stop_with_old_checkit <- function() {
  revision <- checkit_revision()
  url <- "https://github.com/raubreywhite/checkit"
  latest <- tryCatch(git("ls-remote", url, "HEAD"), error = conditionMessage)
  if (!any(startsWith(latest, revision))) {
    cannot_certify(
      "This is not the checkit on GitHub, or GitHub did not answer. ",
      "Install it with pak::pak(\"raubreywhite/checkit\")."
    )
  }
  return(invisible(NULL))
}

# An error about this computer, not about the package.
cannot_certify <- function(...) {
  stop(errorCondition(paste0(...), class = "checkit_cannot_certify"))
}

# The commit of the installed checkit. pak writes it in the DESCRIPTION.
checkit_revision <- function() {
  sha <- utils::packageDescription("checkit")[["RemoteSha"]]
  if (!grepl("^[0-9a-f]{40}$", paste0("", sha))) {
    cannot_certify(
      "The note must name the commit of checkit, and this copy has none. ",
      "Install it with pak::pak(\"raubreywhite/checkit\")."
    )
  }
  return(sha)
}

# The workflow installs these with apt-get. Here a test that needs one could
# skip, so a missing one is an error.
stop_without_system_packages <- function(packages) {
  packages <- strsplit(trimws(paste0("", packages)), "\\s+")[[1]]
  for (package in packages) {
    status <- system2(
      "dpkg",
      c("-s", "--", shQuote(package)),
      stdout = FALSE,
      stderr = FALSE
    )
    if (status != 0) {
      cannot_certify("Install the system package ", package, ".")
    }
  }
  return(invisible(NULL))
}

# The repository that the workflow uses.
workflow_repos <- function(inputs) {
  if (any(nzchar(inputs[["cran"]]))) {
    return(c(CRAN = inputs[["cran"]]))
  }
  snapshot <- inputs[["cran-snapshot"]]
  if (!any(nzchar(snapshot))) {
    if (isFALSE(inputs[["use-public-rspm"]])) {
      # The default of setup-r.
      return(c(CRAN = "https://cloud.r-project.org"))
    }
    snapshot <- "latest"
  }
  os <- if (file.exists("/etc/os-release")) readLines("/etc/os-release")
  codename <- sub(
    "^VERSION_CODENAME=",
    "",
    grep("^VERSION_CODENAME=", os, value = TRUE)
  )
  linux <- paste0("__linux__/", codename, "/", recycle0 = TRUE)
  return(c(
    CRAN = paste0("https://packagemanager.posit.co/cran/", linux, snapshot)
  ))
}

# Installs what setup-r-dependencies installs in the workflow.
install_dependencies <- function(dir, lib, repos, extra) {
  withr::local_dir(dir)
  withr::local_options(repos = repos)
  needs <- read.dcf("DESCRIPTION", "Config/Needs/check")[[1]]
  refs <- trimws(unlist(strsplit(c(needs, extra), "[,\n]")))
  refs <- unique(c(
    "deps::.",
    "any::rcmdcheck",
    refs[nzchar(refs) & !is.na(refs)]
  ))
  tryCatch(
    pak::pak(refs, lib = lib, ask = FALSE, dependencies = TRUE),
    error = function(e) {
      return(cannot_certify(
        "The dependencies did not install: ",
        conditionMessage(e)
      ))
    }
  )
  return(invisible(lib))
}

# A copy of the R installation, made of links, with only the packages that come
# with R. Its own library is always on the search path, and on some computers it
# holds many other packages. These would hide a dependency that is not declared.
clean_r_home <- function(home) {
  link <- function(from, to) {
    dir.create(file.path(home, to), showWarnings = FALSE)
    return(file.symlink(from, file.path(home, to)))
  }
  old <- R.home()
  top <- list.files(old, full.names = TRUE)
  link(top[!basename(top) %in% c("bin", "library")], "")
  own <- rownames(utils::installed.packages(.Library, priority = "high"))
  link(file.path(.Library, own), "library")
  bin <- list.files(file.path(old, "bin"), full.names = TRUE)
  link(bin[basename(bin) != "R"], "bin")
  # The script R names its own folder.
  start <- readLines(file.path(old, "bin", "R"))
  start <- sub("^R_HOME_DIR=.*", paste0("R_HOME_DIR=", shQuote(home)), start)
  writeLines(start, file.path(home, "bin", "R"))
  Sys.chmod(file.path(home, "bin", "R"), "755")
  return(home)
}

# Runs R CMD check as the workflow does, in an R process that has only the
# library `lib` and an empty home folder.
run_r_cmd_check <- function(
  dir,
  lib,
  repos,
  args = "--as-cran",
  env = character()
) {
  r_home <- clean_r_home(withr::local_tempdir("checkit_r_"))
  withr::local_dir(withr::local_tempdir("checkit_check_"))
  withr::local_envvar(c(
    HOME = withr::local_tempdir("checkit_home_"),
    # Rscript starts the R of this folder.
    RHOME = r_home,
    R_HOME = NA,
    XDG_CONFIG_HOME = NA,
    XDG_CACHE_HOME = NA,
    XDG_DATA_HOME = NA,
    R_PROFILE_USER = NA,
    R_ENVIRON_USER = NA,
    R_LIBS = lib,
    R_LIBS_USER = lib,
    R_LIBS_SITE = lib,
    R_KEEP_PKG_SOURCE = "yes",
    NOT_CRAN = "true",
    CI = "true",
    TESTTHAT_CPUS = min(8L, parallel::detectCores(), na.rm = TRUE),
    "_R_CHECK_FORCE_SUGGESTS_" = "false",
    "_R_CHECK_CRAN_INCOMING_" = "false",
    env
  ))
  script <- withr::local_tempfile(
    fileext = ".R",
    lines = c(
      paste0("options(repos = ", deparse1(repos), ")"),
      "rcmdcheck::rcmdcheck(",
      paste0("  ", deparse1(dir), ","),
      paste0("  args = ", deparse1(c("--no-manual", args)), ","),
      "  build_args = \"--no-manual\",",
      "  error_on = \"note\"",
      ")"
    )
  )
  status <- system2(file.path(r_home, "bin", "Rscript"), shQuote(script))
  if (status != 0) {
    stop("R CMD check failed, so there is no note.", call. = FALSE)
  }
  return(invisible(NULL))
}
