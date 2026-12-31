# The version check of check_package(). A version is a date, YYYY.M.D or YY.M.D,
# and each push that changes the built package needs a new one.

# The findings on the version of the package in the working directory, against
# the commit `base`.
check_version <- function(base) {
  # The limit on the date is for the next push of one branch. Another branch, and
  # a merge, can be further ahead.
  is_next <- is_commit(base) && is.null(commit_of("HEAD^2"))
  base <- find_base(base)
  if (is.null(base)) {
    cat("Skipped: there is no commit on a remote to compare with.\n")
    return(character())
  }
  old <- tryCatch(
    git("show", paste0(base, ":./DESCRIPTION"), stderr = FALSE),
    error = function(e) return(NULL)
  )
  if (is.null(old)) {
    cat("The package is new.\n")
    return(character())
  }
  # The files themselves, not the history: a forced push can go back.
  changed <- built_files(
    git("diff", "--name-only", "--no-renames", "--relative", base)
  )
  cat(
    length(changed),
    " files of the built package differ from ",
    substr(base, 1, 7),
    ".\n",
    sep = ""
  )
  if (length(changed) == 0) {
    return(character())
  }
  old <- read.dcf(textConnection(old), "Version")[[1]]
  new <- read.dcf("DESCRIPTION", "Version")[[1]]
  fault <- version_fault(new, old, release_day(), is_next)
  if (length(fault) > 0) {
    return(fault)
  }
  return(news_fault(new))
}

# GitHub gives zeros for the old commit of a new branch, and nothing for a run
# that is not a push.
is_commit <- function(base) {
  return(any(grepl("[^0]", base)))
}

commit_of <- function(ref) {
  return(tryCatch(
    git("rev-parse", "--verify", paste0(ref, "^{commit}"), stderr = FALSE),
    error = function(e) return(NULL)
  ))
}

# The commit to compare with: `base`, or else the default branch of the remote.
find_base <- function(base) {
  withr::local_envvar(GIT_TERMINAL_PROMPT = "0")
  fetch <- function(ref) {
    return(tryCatch(
      git("fetch", "--quiet", "origin", ref, stderr = FALSE),
      error = function(e) return(NULL)
    ))
  }
  if (!is_commit(base)) {
    is_new <- !is.null(fetch("HEAD"))
    return(commit_of(if (is_new) "FETCH_HEAD" else "refs/remotes/origin/HEAD"))
  }
  if (is.null(commit_of(base))) {
    fetch(base)
  }
  found <- commit_of(base)
  if (is.null(found)) {
    stop("Cannot read the commit to compare with: ", base, call. = FALSE)
  }
  return(found)
}

# The files of `files` that R CMD build puts in the package. A pattern of
# .Rbuildignore can match the file or a folder above it.
built_files <- function(files) {
  patterns <- c(
    "^\\.(Rbuildignore|gitignore|gitattributes)$",
    if (file.exists(".Rbuildignore")) readLines(".Rbuildignore", warn = FALSE)
  )
  patterns <- patterns[nzchar(trimws(patterns))]
  is_ignored <- function(file) {
    parts <- strsplit(file, "/", fixed = TRUE)[[1]]
    paths <- Reduce(file.path, parts, accumulate = TRUE)
    hits <- vapply(
      patterns,
      function(p) return(any(grepl(p, paths, perl = TRUE, ignore.case = TRUE))),
      logical(1)
    )
    return(any(hits))
  }
  return(files[!vapply(files, is_ignored, logical(1))])
}

# Today in Norway. GitHub uses UTC, so a push just after midnight would
# otherwise have a version of tomorrow there.
release_day <- function() {
  return(as.Date(Sys.time(), tz = "Europe/Oslo"))
}

# What is wrong with the version `new` after the version `old`, or nothing. The
# limit on the date applies when `is_next` is TRUE.
version_fault <- function(new, old, today, is_next = TRUE) {
  width <- year_width(old)
  latest <- max(today, day_after(old), na.rm = TRUE)
  day <- version_day(new)
  wrong <- if (is.na(day)) {
    "is not a date such as 2026.8.6, without leading zeroes"
  } else if (!is.na(width) && year_width(new) != width) {
    paste("does not write the year as", old, "does")
  } else if (package_version(new) <= package_version(old)) {
    paste0("is not higher than ", old, ", the version before this push")
  } else if (is_next && day > latest) {
    paste("is further ahead than needed after", old)
  }
  if (is.null(wrong)) {
    return(character())
  }
  year <- format(latest, if (identical(width, 2L)) "%y" else "%Y")
  use <- paste(
    c(year, as.integer(format(latest, c("%m", "%d")))),
    collapse = "."
  )
  return(paste0(
    "Version ",
    new,
    " ",
    wrong,
    ". Use ",
    use,
    " in DESCRIPTION and in the first heading of NEWS.md."
  ))
}

# The digits of the year in a version: 4, 2, or NA when it is not a date.
year_width <- function(version) {
  if (!grepl("^([0-9]{2}|[0-9]{4})\\.[0-9]+\\.[0-9]+$", version)) {
    return(NA_integer_)
  }
  return(nchar(sub("\\..*", "", version)))
}

# The date of a version, or NA when it is not a real date or has leading zeroes.
version_day <- function(version) {
  if (!grepl("^([0-9]{2})?[0-9]{2}(\\.[1-9][0-9]?){2}$", version)) {
    return(as.Date(NA))
  }
  long <- if (year_width(version) == 2) paste0("20", version) else version
  return(as.Date(long, format = "%Y.%m.%d"))
}

# The first real date after a version. After 27.3.54, which is not a date, it is
# 1 April.
day_after <- function(version) {
  day <- version_day(version)
  if (!is.na(day) || is.na(year_width(version))) {
    return(day + 1)
  }
  parts <- as.integer(strsplit(version, ".", fixed = TRUE)[[1]])
  month <- min(parts[2], 12)
  return(as.Date(sprintf(
    "%d-%d-1",
    parts[1] %% 2000 + 2000 + month %/% 12,
    month %% 12 + 1
  )))
}

# The first heading of NEWS.md names the version.
news_fault <- function(version) {
  news <- if (file.exists("NEWS.md")) readLines("NEWS.md", warn = FALSE)
  heading <- grep("^#", news, value = TRUE)[1]
  named <- regmatches(heading, regexpr("[0-9]+([.-][0-9]+)+", heading))
  if (identical(named, version)) {
    return(character())
  }
  return(paste0(
    "The first heading of NEWS.md does not name version ",
    version,
    ". Add a heading for it."
  ))
}
