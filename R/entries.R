# The files of a project folder that the rules read, and the git helpers. A
# scope function MAY call folder_entries() for its element `entries`.

# The files and folders of an OS or an editor. No rule reads them.
dropping_files <- c(".DS_Store", ".Rhistory", ".RData")
dropping_folders <- c(".git", ".Rproj.user")

# Every file and folder that the rules read, as paths relative to `path`.
# When `path` is the top folder of a git repository, these are the files
# that git tracks or that git does not ignore, and their folders. Otherwise
# they are the files and folders on disk. The droppings are left out in both
# cases, and so is each folder of `ignore` with everything under it.
folder_entries <- function(path, ignore = character(0)) {
  files <- git_files(path)
  if (is.null(files)) {
    out <- disk_entries(path)
  } else {
    out <- c(files, parent_folders(files))
  }
  parts <- strsplit(out, "/", fixed = TRUE)
  dropping <- vapply(
    parts,
    function(p) {
      name <- p[length(p)]
      return(
        any(p %in% dropping_folders) ||
          name %in% dropping_files ||
          startsWith(name, "~$")
      )
    },
    logical(1)
  )
  out <- out[!dropping]
  top <- sub("/.*$", "", out)
  return(out[!top %in% ignore])
}

# Every file and folder on disk under `path`, the top-level droppings
# folders left out.
disk_entries <- function(path) {
  top <- list.files(path, all.files = TRUE, no.. = TRUE)
  top <- setdiff(top, dropping_folders)
  out <- top
  for (t in top[dir.exists(file.path(path, top))]) {
    inner <- list.files(
      file.path(path, t),
      all.files = TRUE,
      recursive = TRUE,
      include.dirs = TRUE,
      no.. = TRUE
    )
    out <- c(out, file.path(t, inner))
  }
  return(out)
}

# `git ls-files --cached --others --exclude-standard` in `path`, or NULL when
# `path` is not the top folder of a git repository. A tracked file that is
# deleted on disk is left out.
git_files <- function(path) {
  git <- Sys.which("git")
  if (!nzchar(git)) {
    return(NULL)
  }
  top <- suppressWarnings(system2(
    git,
    c("-C", shQuote(path), "rev-parse", "--show-toplevel"),
    stdout = TRUE,
    stderr = FALSE
  ))
  if (!is.null(attr(top, "status")) || length(top) != 1) {
    return(NULL)
  }
  if (!identical(normalizePath(top), normalizePath(path))) {
    return(NULL)
  }
  files <- system2(
    git,
    c(
      "-c",
      "core.quotepath=off",
      "-C",
      shQuote(path),
      "ls-files",
      "--cached",
      "--others",
      "--exclude-standard"
    ),
    stdout = TRUE,
    stderr = FALSE
  )
  if (!is.null(attr(files, "status"))) {
    stop("git ls-files failed in ", path, call. = FALSE)
  }
  files <- unique(files)
  return(files[file.exists(file.path(path, files))])
}

# Every folder above the files, as paths relative to the project folder.
parent_folders <- function(files) {
  out <- character(0)
  folders <- dirname(files)
  while (length(folders) > 0) {
    folders <- unique(folders[folders != "."])
    out <- c(out, folders)
    folders <- dirname(folders)
  }
  return(unique(out))
}

# The path of git, or "" when git is not installed. In one place, so that
# the tests can mock it.
git_binary <- function() {
  return(Sys.which("git"))
}

# TRUE when the folder `path` is in the work tree of a git repository.
in_git_repository <- function(git, path) {
  inside <- suppressWarnings(system2(
    git,
    c("-C", shQuote(path), "rev-parse", "--is-inside-work-tree"),
    stdout = TRUE,
    stderr = FALSE
  ))
  return(identical(as.character(inside), "true"))
}
