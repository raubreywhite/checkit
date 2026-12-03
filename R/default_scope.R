#' The default scope of the general rules
#'
#' `default_scope()` gives the files that each rule of [general_rules()]
#' reads in the project folder `path`. It is the default `scope` of
#' [folder_findings()].
#'
#' The list has these elements:
#' - `entries`: each file and folder of the project, as paths relative to
#'   `path`. In the top folder of a git repository, these are the files that
#'   git tracks or does not ignore, and their folders. Otherwise they are the
#'   files and folders on disk. The files and folders of an OS or an editor,
#'   such as `.DS_Store` and `.git`, are left out.
#' - `code`, `scripts` and `scripts_sorted`: the `.R` files of `entries`
#'   under the folder `R/`. `scripts_sorted` has them in the C locale order.
#' - `exempt_paths`: the paths of `entries` that `lower_case_names` passes.
#'   These are the files and folders named `README.md`, `CHANGELOG.md`,
#'   `NEWS.md`, `AGENTS.md`, `CLAUDE.md`, `LICENSE`, `DESCRIPTION` or
#'   `NAMESPACE` at any depth. So an R package passes on its standard files.
#'   The
#'   folder `R` at the top level holds the code, and it is exempt too. So is
#'   each file at the top level whose name starts with a dot or ends with
#'   `.Rproj`.
#' - `changelog_code`: `"^R/"`, so a change under `R/` needs a change to
#'   `CHANGELOG.md`.
#' - `frozen`: one element for each file of `entries` whose name ends with
#'   `.frozen.md5`. Its `covers` are the files on disk now in the folder of
#'   the manifest, at any depth and hidden files included. A file whose name
#'   ends with `.frozen.md5` is not in `covers`. A file under a folder
#'   `.git` is not in `covers` either, because git changes these files. Its
#'   `missing_detail` is `NULL`, so no manifest is required.
#'
#' Each path in a manifest is relative to `path`. So write a manifest with
#' `freeze(home = path)`, and put it in the folder that it freezes.
#'
#' @param path The project folder.
#' @param ignore The top-level folders to leave out of `entries`, and so out
#'   of each element that comes from it.
#' @return A named list with the elements `entries`, `code`, `scripts`,
#'   `scripts_sorted`, `exempt_paths`, `changelog_code` and `frozen`.
#' @examples
#' home <- file.path(tempdir(), "checkit_scope_example")
#' dir.create(file.path(home, "R"), recursive = TRUE)
#' dir.create(file.path(home, "data"))
#' writeLines("x <- 1", file.path(home, "R", "f.R"))
#' writeLines("a,b", file.path(home, "data", "raw.csv"))
#' checkit::freeze("data", "data/data.frozen.md5", home = home)
#' scope <- checkit::default_scope(home)
#' scope$code
#' scope$frozen[[1]]$covers
#' unlink(home, recursive = TRUE)
#' @family runner
#' @export
default_scope <- function(path, ignore = character(0)) {
  entries <- folder_entries(path, ignore)
  is_dir <- dir.exists(file.path(path, entries))
  code <- entries[grepl("^R/.+\\.R$", entries) & !is_dir]
  exempt_names <- c(
    "README.md",
    "CHANGELOG.md",
    "NEWS.md",
    "AGENTS.md",
    "CLAUDE.md",
    "LICENSE",
    "DESCRIPTION",
    "NAMESPACE"
  )
  root_tool <- !grepl("/", entries, fixed = TRUE) &
    (startsWith(entries, ".") | grepl("\\.Rproj$", entries)) &
    !is_dir
  manifests <- entries[grepl("\\.frozen\\.md5$", entries) & !is_dir]
  return(list(
    entries = entries,
    code = code,
    scripts = code,
    scripts_sorted = sort(code, method = "radix"),
    exempt_paths = entries[
      basename(entries) %in% exempt_names | root_tool | entries == "R"
    ],
    changelog_code = "^R/",
    frozen = lapply(manifests, function(m) {
      return(list(
        manifest = m,
        covers = manifest_covers(path, m),
        missing_detail = NULL
      ))
    })
  ))
}

# The files on disk now in the folder of the manifest `manifest`, at any
# depth, relative to `path`, other than each *.frozen.md5 file and each file
# under a folder .git.
manifest_covers <- function(path, manifest) {
  folder <- dirname(manifest)
  inner <- list.files(
    file.path(path, folder),
    recursive = TRUE,
    all.files = TRUE,
    no.. = TRUE
  )
  inner <- inner[!grepl("\\.frozen\\.md5$", basename(inner))]
  inner <- inner[!grepl("(^|/)\\.git/", inner)]
  if (folder == ".") {
    return(inner)
  }
  return(file.path(folder, inner))
}
