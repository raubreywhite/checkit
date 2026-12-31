# Check the source of an R package

`check_package()` runs the static checks of an R package and reports
every finding of every check. It does not run the tests or
`R CMD check`.

## Usage

``` r
check_package(
  path = ".",
  max_loc = 1000,
  loc_allowlist = character(),
  word_limits = character(),
  max_cyclocomp = 15,
  lint_allowlist = character(),
  undesirable_functions = character(),
  lintr_version = "3.4.0",
  cyclocomp_version = "1.1.2",
  base = NULL
)
```

## Arguments

- path:

  The folder of the package.

- max_loc:

  The number of code lines that one code file may hold, as
  [`loc_per_file()`](https://www.rwhite.no/checkit/reference/loc_per_file.md)
  counts them.

- loc_allowlist:

  The code files that may hold more than `max_loc` lines.

- word_limits:

  Word limits for text files that are not articles. Write each one as
  `<path>: <words>`, for example `"inst/templates/report.md: 900"`.

- max_cyclocomp:

  The cyclomatic complexity that one function may have.

- lint_allowlist:

  The lints to accept. Write each one as `<path>:<linter>`, for example
  `"R/plan.R:seq_linter"`.

- undesirable_functions:

  Functions that this package must not call, in addition to the shared
  list. Write each one as `<function>: <what to use instead>`.

- lintr_version, cyclocomp_version:

  The exact versions of lintr and cyclocomp. Another version can give
  other lints, so it is a finding.

- base:

  The commit to compare the version with. The default is the default
  branch of the remote `origin`.

## Value

A data.frame with one row per finding, invisibly. The column `check` is
the name of the check, and the column `finding` is the text.

When R is not interactive and there is a finding, the function quits R
with status 1, so a script that calls it fails.

## Details

Call it in the folder of the package, or from a terminal:

    Rscript -e 'checkit::check_package()'

An error in one check is a finding of that check, and the other checks
still run. These are the checks:

- **Code files**: the package has a code file. A code file is a file in
  `R/`, `R/unix/` or `R/windows/` with the extension `.R`, `.r`, `.S`,
  `.s` or `.q`.

- **Version**: when a file of the built package differs from `base`, the
  version is higher than that of `base`. The version is a date,
  `YYYY.M.D` or `YY.M.D`, in the form that `base` has. The first heading
  of `NEWS.md` names it. When you give `base`, the date is at most today
  in Norway, or one day after the version of `base` when that is later.
  This limit is not for a merge, because the other branch can be further
  ahead. A change to files in `.Rbuildignore` needs no new version. A
  `base` that git cannot read is a finding. Without `base` and without a
  remote, the check does nothing.

- **Code lines**: no code file holds more than `max_loc` code lines.

- **Words**: no article holds more than 2500 words or a table cell of
  more than 30 words, as
  [`words_per_file()`](https://www.rwhite.no/checkit/reference/words_per_file.md)
  counts them. An article is an `.Rmd` or `.qmd` file in `vignettes/`
  whose name does not start with `_`. No argument changes these two
  limits.

- **Lint**: lintr finds nothing in the code files with a fixed list of
  linters. The complexity of an R6 class is that of each method on its
  own. A `.lintr` file in the package has no effect.

- **Documented functions**: each `package::function` in `README.md`,
  `index.md`, the `.Rmd` files of `vignettes/` and the code files
  exists. The check reads this package and its sibling packages. It gets
  the siblings from GitHub.

- **pkgdown configuration**:
  [`pkgdown::check_pkgdown()`](https://pkgdown.r-lib.org/reference/check_pkgdown.html)
  finds no problem. The check installs pkgdown and the packages of the
  field `Config/Needs/website` in a temporary library.

The checks need the packages lintr, xml2 and pak, the programs pandoc
and git, and a connection to the internet.

## Allow an exception

Name the file in `loc_allowlist`, or the file and the linter in
`lint_allowlist`. Each argument takes a character vector, or one string
with one entry per line. Each path starts at the folder of the package.

    checkit::check_package(
      loc_allowlist = "R/long.R",
      lint_allowlist = c("R/plan.R:seq_linter", "R/plan.R:return_linter")
    )

An entry is itself a finding when it does not have the correct form,
when it names no code file, and when it accepts no lint. An entry of
`loc_allowlist` stays valid when its file is no longer above the limit.

## See also

[`check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.md),
which checks a project folder.

Other package checks:
[`certify()`](https://www.rwhite.no/checkit/reference/certify.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs the internet
checkit::check_package("path/to/package")
} # }
```
