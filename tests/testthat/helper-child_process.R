# Run one checkit call in a child Rscript process under the locale `loc`.
# The child loads the same checkit as this session: the installed package under
# R CMD check, the source tree under devtools::test().
run_checkit_child <- function(code, loc, env = character()) {
  pkg_path <- getNamespaceInfo(asNamespace("checkit"), "path")
  installed <- file.exists(file.path(pkg_path, "Meta", "package.rds"))
  load_line <- if (installed) {
    sprintf(
      "suppressPackageStartupMessages(library(checkit, lib.loc = %s))",
      deparse(dirname(pkg_path))
    )
  } else {
    sprintf("pkgload::load_all(%s, quiet = TRUE)", deparse(pkg_path))
  }
  script <- tempfile(fileext = ".R")
  out <- tempfile(fileext = ".txt")
  writeLines(
    c(
      load_line,
      sprintf("out <- %s", deparse(out)),
      "cat('LOCALE=', Sys.getlocale('LC_COLLATE'), '\\n', file = out, sep = '')",
      code
    ),
    script
  )
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    script,
    env = c(
      paste0("LC_ALL=", loc),
      paste0("R_LIBS=", paste(.libPaths(), collapse = .Platform$path.sep)),
      env
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  testthat::expect_true(
    file.exists(out),
    info = paste(status, collapse = "\n")
  )
  return(readLines(out))
}
