# A folder with a run script, a folder of functions with one .R file with
# CR LF line ends, and a text file with CR LF line ends.
local_freeze_home <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(home, "v01_functions", "sub"), recursive = TRUE)
  writeBin(charToRaw("x <- 1\n"), file.path(home, "v01_run.R"))
  writeBin(
    charToRaw("f <- function() {\r\n  return(1)\r\n}\r\n"),
    file.path(home, "v01_functions", "a.R")
  )
  writeBin(charToRaw("g <- 2\n"), file.path(home, "v01_functions", "b.R"))
  writeBin(charToRaw("a\r\nb\r\n"), file.path(home, "v01_functions", "sub", "n.txt"))
  writeBin(charToRaw("h <- 3\n"), file.path(home, "v01_functions", ".hidden.R"))
  return(home)
}

md5_of <- function(bytes) {
  f <- withr::local_tempfile()
  writeBin(charToRaw(bytes), f)
  return(unname(tools::md5sum(f)))
}

test_that("freeze() writes md5sum lines, sorted in the C locale, with CR LF read as LF in an .R file only", {
  home <- local_freeze_home()
  out <- freeze(
    c("v01_functions", "v01_run.R"),
    "v01_frozen.md5",
    home = home
  )
  expect_identical(out, "v01_frozen.md5")
  bytes <- readBin(file.path(home, "v01_frozen.md5"), "raw", 10000)
  expect_false(any(bytes == as.raw(13L)))
  expect_identical(
    readLines(file.path(home, "v01_frozen.md5")),
    c(
      paste0(md5_of("h <- 3\n"), "  v01_functions/.hidden.R"),
      paste0(md5_of("f <- function() {\n  return(1)\n}\n"), "  v01_functions/a.R"),
      paste0(md5_of("g <- 2\n"), "  v01_functions/b.R"),
      paste0(md5_of("a\r\nb\r\n"), "  v01_functions/sub/n.txt"),
      paste0(md5_of("x <- 1\n"), "  v01_run.R")
    )
  )
})

test_that("freeze() writes no line for its own manifest and writes over an old manifest", {
  home <- local_freeze_home()
  writeLines("old", file.path(home, "v01_functions", "frozen.md5"))
  freeze("v01_functions", "v01_functions/frozen.md5", home = home)
  lines <- readLines(file.path(home, "v01_functions", "frozen.md5"))
  expect_length(lines, 4)
  expect_false(any(grepl("frozen.md5", lines, fixed = TRUE)))
})

test_that("freeze() stops on a path that does not exist and writes nothing", {
  home <- local_freeze_home()
  expect_error(
    freeze(c("v01_run.R", "v02_run.R"), "m.md5", home = home),
    "cannot find these paths in .*: v02_run.R$"
  )
  expect_false(file.exists(file.path(home, "m.md5")))
})
