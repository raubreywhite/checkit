# Small packages for the tests of check_package().

# A package with one exported function, in a temporary folder, with the files
# `files`: a list of lines, named by the path.
fake_package <- function(files = list(), env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  base <- list(
    DESCRIPTION = c(
      "Package: fakepkg",
      "Title: A Fake Package",
      "Version: 0.0.1",
      "Description: Holds one function.",
      "License: MIT + file LICENSE",
      "URL: https://example.com/fakepkg"
    ),
    NAMESPACE = "export(one)",
    "R/one.R" = c("one <- function(x) {", "  return(x)", "}"),
    "README.md" = "Use `fakepkg::one()`."
  )
  files <- utils::modifyList(base, files)
  for (f in names(files)) {
    dir.create(dirname(file.path(home, f)), FALSE, recursive = TRUE)
    writeLines(files[[f]], file.path(home, f))
  }
  return(home)
}

# The findings of check_package() in the package `home`, as "<check>: <text>".
# It does not quit R, and the pkgdown check does not run.
package_findings <- function(home, ...) {
  local_mocked_bindings(
    quit_r = function(status) return(NULL),
    check_pkgdown_config = function() return(character())
  )
  utils::capture.output(found <- check_package(home, ...))
  return(paste0(found$check, ": ", found$finding, recycle0 = TRUE))
}

lines_of_code <- function(n) {
  return(rep("x <- 1", n))
}

# A function with `n` branches.
branches <- function(n) {
  return(c(
    "function(x) {",
    paste0("  if (x == ", seq_len(n), ") x <- x + 1"),
    "  return(x)",
    "}"
  ))
}
