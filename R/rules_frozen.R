# The rule frozen_versions_unchanged: each manifest of freeze() still
# matches the files that it covers.

# The rule frozen_versions_unchanged. Each element of files$frozen is a list
# with `manifest`, `covers` and `missing_detail`:
# - a manifest that is absent gives a FAIL with `missing_detail`, unless
#   `missing_detail` is NULL. These rows come first, in the order of
#   files$frozen.
# - each manifest on disk, in radix order, gives a FAIL for its first line
#   that is not "<md5>  <path>", and a FAIL for each file that changed, was
#   removed or was added, in radix order of the path. The files now are those
#   of `covers`. `writer` is the function that writes a manifest, and the
#   details name it.
rule_frozen_versions_unchanged <- function(
  path,
  files,
  writer = "checkit::freeze()"
) {
  rule <- "frozen_versions_unchanged"
  frozen <- files$frozen
  manifests <- vapply(frozen, function(x) return(x$manifest), character(1))
  present <- file.exists(file.path(path, manifests)) &
    !dir.exists(file.path(path, manifests))
  required <- !vapply(
    frozen,
    function(x) return(is.null(x$missing_detail)),
    logical(1)
  )
  missing <- frozen[!present & required]
  out <- list(finding_rows(
    rule,
    "FAIL",
    manifests[!present & required],
    vapply(missing, function(x) return(x$missing_detail), character(1))
  ))
  for (i in which(present)[order(manifests[present], method = "radix")]) {
    out <- c(out, manifest_rows(path, frozen[[i]], writer, rule))
  }
  return(bind_findings(out))
}

# The findings of the one manifest `entry` of files$frozen, which exists:
# its first malformed line, and the changes of the files it covers.
manifest_rows <- function(path, entry, writer, rule) {
  f <- entry$manifest
  old <- read_frozen(file.path(path, f))
  out <- list()
  if (length(old$bad) > 0) {
    out[[1]] <- finding_rows(
      rule,
      "FAIL",
      f,
      paste0(
        f,
        ": line ",
        old$bad[1],
        " is not \"<md5>  <path>\" of ",
        writer
      )
    )
  }
  covers <- entry$covers[
    file.exists(file.path(path, entry$covers)) &
      !dir.exists(file.path(path, entry$covers))
  ]
  covers <- sort(unique(covers), method = "radix")
  now <- stats::setNames(
    vapply(file.path(path, covers), text_md5, character(1), USE.NAMES = FALSE),
    covers
  )
  changes <- frozen_changes(old$md5, now)
  out[[length(out) + 1]] <- finding_rows(
    rule,
    "FAIL",
    changes$path,
    paste0(
      changes$path,
      ": ",
      changes$what,
      " after ",
      writer,
      " wrote ",
      f,
      recycle0 = TRUE
    )
  )
  return(out)
}

# The lines of the manifest `file`: `md5`, the md5 named by the path, and
# `bad`, the numbers of the lines that are not "<md5>  <path>". A " *"
# before the path, the binary mode of md5sum, counts as "  ". An empty line
# does not count.
read_frozen <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  number <- seq_along(lines)
  keep <- nzchar(trimws(lines))
  ok <- grepl("^[0-9a-fA-F]{32} [ *].+$", lines)
  good <- keep & ok
  md5 <- stats::setNames(
    tolower(substr(lines[good], 1, 32)),
    substring(lines[good], 35)
  )
  return(list(md5 = md5, bad = number[keep & !ok]))
}

# The differences between the md5 `old` of a manifest and the md5 `new` of
# the files now, as a data.frame with `path` and `what`, sorted by the path
# in the C locale.
frozen_changes <- function(old, new) {
  both <- intersect(names(old), names(new))
  changed <- both[old[both] != new[both]]
  removed <- setdiff(names(old), names(new))
  added <- setdiff(names(new), names(old))
  out <- data.frame(
    path = c(changed, removed, added),
    what = rep(
      c("changed", "removed", "added"),
      c(length(changed), length(removed), length(added))
    )
  )
  return(out[order(out$path, method = "radix"), , drop = FALSE])
}
