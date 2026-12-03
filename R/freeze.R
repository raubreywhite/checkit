#' Freeze files with a manifest of their md5
#'
#' `freeze()` writes the md5 of each file of `paths` to the file `manifest`,
#' in the format of `md5sum`. A rule can then find each file that changed
#' after the freeze.
#'
#' Each line of the manifest is `"<md5>  <path>"`, with two spaces, and ends
#' with LF. `<path>` is relative to `home`. The lines are in the order of the
#' paths, sorted in the C locale. In a file with the extension `.R` or `.r`,
#' `freeze()` reads each CR LF as LF before it takes the md5. R parses the
#' file the same either way, so a checkout with `core.autocrlf = true` gives
#' the same manifest. Every other file gets the md5 of its bytes.
#'
#' A folder in `paths` stands for each file under it, hidden files included.
#' The manifest has no line for itself. `freeze()` writes over an older
#' manifest, and it stops before it writes when a path does not exist.
#'
#' @param paths The files and folders to freeze, relative to `home`.
#' @param manifest The file to write, relative to `home`.
#' @param home The folder that `paths` and `manifest` are relative to. The
#'   default `"."` is the working directory.
#' @return The path `manifest`, invisibly.
#' @examples
#' home <- file.path(tempdir(), "checkit_freeze_example")
#' dir.create(file.path(home, "R"), recursive = TRUE)
#' writeLines("x <- 1", file.path(home, "run.R"))
#' writeLines("f <- function() return(1)", file.path(home, "R", "f.R"))
#' checkit::freeze(c("run.R", "R"), "frozen.md5", home = home)
#' readLines(file.path(home, "frozen.md5"))
#' unlink(home, recursive = TRUE)
#' @family freezing
#' @export
freeze <- function(paths, manifest, home = ".") {
  if (!is.character(paths) || anyNA(paths)) {
    stop("paths MUST be a character vector without NA.", call. = FALSE)
  }
  if (!is_one_string(manifest) || !is_one_string(home)) {
    stop("manifest and home MUST each be one string.", call. = FALSE)
  }
  missing <- paths[!file.exists(file.path(home, paths))]
  if (length(missing) > 0) {
    stop(
      "freeze() cannot find these paths in ",
      home,
      ": ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  files <- freeze_files(paths, home)
  files <- setdiff(files, sub("^\\./", "", manifest))
  files <- sort(files, method = "radix")
  md5 <- vapply(
    file.path(home, files),
    text_md5,
    character(1),
    USE.NAMES = FALSE
  )
  con <- file(file.path(home, manifest), open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(paste0(md5, "  ", files, recycle0 = TRUE), con, sep = "\n")
  return(invisible(manifest))
}

# The files of `paths`, relative to `home`, each once. A folder gives each
# file under it, hidden files included. A leading "./" is dropped.
freeze_files <- function(paths, home) {
  paths <- sub("^\\./", "", paths)
  out <- lapply(paths, function(p) {
    if (!dir.exists(file.path(home, p))) {
      return(p)
    }
    inner <- list.files(
      file.path(home, p),
      recursive = TRUE,
      all.files = TRUE,
      no.. = TRUE
    )
    return(file.path(p, inner))
  })
  return(unique(unlist(out)))
}

# The md5 of the file `file`. A file with the extension .R or .r is hashed
# with each CR LF as LF, because R parses it the same either way. So a
# checkout with core.autocrlf = true gives the md5 of the file with LF line
# ends. Every other file is hashed as its bytes.
text_md5 <- function(file) {
  if (!grepl("\\.[Rr]$", file)) {
    return(unname(tools::md5sum(file)))
  }
  bytes <- readBin(file, "raw", file.size(file))
  cr <- which(bytes == as.raw(13L))
  cr <- cr[cr < length(bytes)]
  crlf <- cr[bytes[cr + 1L] == as.raw(10L)]
  if (length(crlf) == 0) {
    return(unname(tools::md5sum(file)))
  }
  tmp <- tempfile()
  on.exit(unlink(tmp), add = TRUE)
  writeBin(bytes[-crlf], tmp)
  return(unname(tools::md5sum(tmp)))
}
