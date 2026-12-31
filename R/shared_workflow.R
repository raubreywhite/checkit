# Check one commit of a package as the shared GitHub workflow does. certify()
# and inst/hooks/pre-push use this file.

# The workflows that run check_package(). inst/hooks/pre-push has this list too.
shared_workflows <- c(
  "raubreywhite/checkit",
  "raubreywhite/rwtemplate",
  "papadopoulos-lab/pptemplate"
)

# The check of the pre-push hook: check_package() on the commit `sha` of the git
# folder `git_dir`. `base` is the commit that the branch has on the remote, and
# `main` is that of the default branch, for a new branch.
check_commit <- function(git_dir, sha, base, main) {
  dir <- withr::local_tempdir("checkit_commit_")
  export_commit(git_dir, sha, dir, main)
  inputs <- workflow_inputs(dir)
  if (is.null(inputs)) {
    return(invisible(NULL))
  }
  return(invisible(check_with_inputs(dir, inputs, base)))
}

# Makes a repository in the folder `dir` with the files of the commit `sha`. It
# reads the history from the git folder `git_dir`. It has no remote, only the
# commit `main` as the default branch of one.
export_commit <- function(git_dir, sha, dir, main = NULL) {
  objects <- git(
    paste0("--git-dir=", git_dir),
    c("rev-parse", "--path-format=absolute", "--git-path", "objects")
  )
  git("init", "--quiet", dir)
  writeLines(objects, file.path(dir, ".git/objects/info/alternates"))
  git("-C", dir, "checkout", "--quiet", "--detach", sha)
  if (any(nzchar(main))) {
    git("-C", dir, "update-ref", "refs/remotes/origin/HEAD", main)
  }
  return(invisible(dir))
}

# Runs git, and returns what it prints.
git <- function(..., stderr = "") {
  out <- suppressWarnings(system2(
    "git",
    shQuote(c(...)),
    stdout = TRUE,
    stderr = stderr
  ))
  if (!is.null(attr(out, "status"))) {
    stop("This command failed: git ", paste(...), call. = FALSE)
  }
  return(out)
}

# The inputs that the package in `dir` gives to the shared workflow, or NULL
# when it does not call one.
workflow_inputs <- function(dir) {
  files <- list.files(
    file.path(dir, ".github", "workflows"),
    "\\.ya?ml$",
    full.names = TRUE
  )
  shared <- paste0(shared_workflows, "/.github/workflows/r-package.yml")
  for (file in files) {
    for (job in yaml::read_yaml(file)[["jobs"]]) {
      if (sub("@.*", "", paste0("", job[["uses"]])) %in% shared) {
        return(as.list(job[["with"]]))
      }
    }
  }
  return(NULL)
}

# check_package() on the folder `dir`. An input such as max-loc is the argument
# max_loc. The other inputs are for the other jobs of the workflow.
check_with_inputs <- function(dir, inputs, base = NULL) {
  names(inputs) <- gsub("-", "_", names(inputs), fixed = TRUE)
  known <- setdiff(names(formals(check_package)), c("path", "base"))
  args <- inputs[names(inputs) %in% known]
  return(do.call(check_package, c(list(path = dir, base = base), args)))
}
