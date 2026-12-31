# The documented functions check of check_package(). A renamed or deleted
# function stays in the prose, in comments and in code templates inside strings,
# where no linter looks. NEWS.md is not read, because it names old functions on
# purpose.

# The sibling packages, each with its GitHub repository. A package joins the
# check when it is in this list.
sibling_packages <- c(
  batchit = "papadopoulos-lab/batchit",
  checkit = "raubreywhite/checkit",
  cohort = "raubreywhite/cohort",
  cs9 = "niphr/cs9",
  cs9example = "niphr/cs9example",
  csalert = "niphr/csalert",
  csdata = "niphr/csdata",
  csdb = "niphr/csdb",
  csdocs = "niphr/csdocs",
  csmaps = "niphr/csmaps",
  csstyle = "niphr/csstyle",
  cstidy = "niphr/cstidy",
  cstime = "niphr/cstime",
  csutil = "niphr/csutil",
  mht = "skalkidou-lab/mht",
  org = "raubreywhite/org",
  pbn = "raubreywhite/pbn",
  plnr = "raubreywhite/plnr",
  swereg = "papadopoulos-lab/swereg",
  writeit = "raubreywhite/writeit"
)

# The references to a function that does not exist, in the documentation and in
# the code files `files`.
check_documented_functions <- function(files) {
  own <- read.dcf("DESCRIPTION", "Package")[[1]]
  files <- c(
    list.files(".", "^(README|index)\\.md$"),
    list.files("vignettes", "\\.Rmd$", recursive = TRUE, full.names = TRUE),
    files
  )
  pattern <- paste0(
    "(?<![A-Za-z0-9._])(",
    paste(union(names(sibling_packages), own), collapse = "|"),
    ")::(\\.?[A-Za-z][A-Za-z0-9._]*)"
  )
  refs <- do.call(rbind, lapply(files, function_references, pattern = pattern))
  faults <- character()
  for (package in unique(refs$package)) {
    known <- tryCatch(
      list(names = public_names(package, own)),
      error = function(e) return(list(fault = conditionMessage(e)))
    )
    bad <- refs[
      refs$package == package & !refs$name %in% known$names,
      ,
      drop = FALSE
    ]
    faults <- c(
      faults,
      if (!is.null(known$fault)) {
        known$fault
      } else {
        paste0(
          bad$file,
          ":",
          bad$line,
          "  ",
          package,
          "::",
          bad$name,
          " does not exist, or is not exported.",
          recycle0 = TRUE
        )
      }
    )
  }
  cat(
    "Checked ",
    NROW(refs),
    " references in ",
    length(files),
    " files.\n",
    sep = ""
  )
  return(faults)
}

# One row for each package::name in the file `file`.
function_references <- function(file, pattern) {
  text <- readLines(file, warn = FALSE)
  hits <- regmatches(text, gregexpr(pattern, text, perl = TRUE))
  # A full stop after the name ends the sentence.
  ref <- sub("\\.+$", "", unlist(hits))
  return(data.frame(
    file = rep(file, length(ref)),
    line = rep(seq_along(hits), lengths(hits)),
    package = sub("::.*", "", ref),
    name = sub(".*::", "", ref)
  ))
}

# Every name that package::name can reach: the exports, and the datasets, one
# file in data/ for each. A sibling comes from its main branch, without the
# content of the large data files.
public_names <- function(package, own) {
  dir <- "."
  if (package == own) {
    data <- list.files("data")
  } else {
    dir <- file.path(withr::local_tempdir("checkit_sibling_"), package)
    clone_sibling(sibling_packages[[package]], dir)
    data <- system2(
      "git",
      c("-C", shQuote(dir), "ls-tree", "--name-only", "HEAD", "data/"),
      stdout = TRUE
    )
  }
  path <- normalizePath(dir)
  ns <- parseNamespaceFile(basename(path), dirname(path))
  return(c(ns$exports, sub("\\.[A-Za-z]+$", "", basename(data))))
}

clone_sibling <- function(repository, dir) {
  # Without this, git asks for a password when the repository is not there.
  withr::local_envvar(GIT_TERMINAL_PROMPT = "0")
  status <- system2(
    "git",
    c(
      "clone",
      "--quiet",
      "--depth",
      "1",
      "--filter=blob:none",
      "--sparse",
      paste0("https://github.com/", repository),
      shQuote(dir)
    )
  )
  if (status != 0) {
    stop("Could not read ", repository, " from GitHub.", call. = FALSE)
  }
  return(invisible(NULL))
}
