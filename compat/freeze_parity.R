# Compares the manifest of checkit::freeze() with the manifest of
# pbn::freeze_version() for the same files, byte for byte.
#
# Run it from the top folder of checkit:
#
#   Rscript compat/freeze_parity.R --lib <library>
#
# <library> MUST hold pbn, built from `git archive b4d9bb5` of pbn, and the
# checkit to test. The script builds the version v01 of a pbn project in a
# temporary folder: v01_run.R, v01_functions/a.R with CR LF line ends and
# v01_functions/b.R. It exits 0 when the two manifests are identical, and 1
# with the two manifests otherwise.

args <- commandArgs(trailingOnly = TRUE)
at <- match("--lib", args)
if (is.na(at) || at == length(args)) {
  stop("Give the library as --lib <library>.", call. = FALSE)
}
lib <- normalizePath(args[[at + 1]], mustWork = TRUE)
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
  ", checkit ",
  as.character(utils::packageVersion("checkit")),
  ", from ",
  lib,
  "\n",
  sep = ""
)

home <- tempfile("freeze_parity_")
dir.create(file.path(home, "v01_functions"), recursive = TRUE)
writeBin(
  charToRaw("pbn::initialize_project(version = \"v01\")\n"),
  file.path(home, "v01_run.R")
)
writeBin(
  charToRaw("a <- function() {\r\n  return(1)\r\n}\r\n"),
  file.path(home, "v01_functions", "a.R")
)
writeBin(
  charToRaw("b <- function() {\n  return(2)\n}\n"),
  file.path(home, "v01_functions", "b.R")
)

pbn::freeze_version("v01", home = home)
checkit::freeze(
  c("v01_functions/b.R", "v01_run.R", "v01_functions/a.R"),
  "checkit_frozen.md5",
  home = home
)

read_bytes <- function(file) {
  return(readBin(file, "raw", file.size(file)))
}
want <- read_bytes(file.path(home, "v01_frozen.md5"))
got <- read_bytes(file.path(home, "checkit_frozen.md5"))
same <- identical(want, got)
if (!same) {
  cat("The manifests differ.\n")
  cat("pbn::freeze_version():\n")
  writeLines(readLines(file.path(home, "v01_frozen.md5")))
  cat("checkit::freeze():\n")
  writeLines(readLines(file.path(home, "checkit_frozen.md5")))
} else {
  cat("The manifests are identical:", length(want), "bytes.\n")
  writeLines(readLines(file.path(home, "checkit_frozen.md5")))
}
unlink(home, recursive = TRUE)
quit(save = "no", status = if (same) 0L else 1L)
