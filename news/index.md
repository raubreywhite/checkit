# Changelog

## checkit 2027.1.2

- With `git config --global checkit.certify true`, the hook `pre-push`
  calls
  [`certify()`](https://www.rwhite.no/checkit/reference/certify.md) for
  the commit that is checked out. A failed check stops the push. A
  computer that cannot certify pushes as before, and GitHub runs every
  check.
- The shared workflow and
  [`certify()`](https://www.rwhite.no/checkit/reference/certify.md) run
  the tests on more cores, 4 on GitHub and up to 8 on your computer.
  This has an effect only in a package with
  `Config/testthat/parallel: true`.

## checkit 2027.1.1

- [`certify()`](https://www.rwhite.no/checkit/reference/certify.md) is
  new. It runs
  [`check_package()`](https://www.rwhite.no/checkit/reference/check_package.md)
  and `R CMD check` on the last commit, and writes a git note when all
  pass. GitHub then skips `R CMD check` for that commit.
  [`?certify`](https://www.rwhite.no/checkit/reference/certify.md) tells
  how to use it.
- `inst/hooks/pre-push` is new. This git hook runs
  [`check_package()`](https://www.rwhite.no/checkit/reference/check_package.md)
  on each commit that goes out, and a finding stops the push.
- [`check_package()`](https://www.rwhite.no/checkit/reference/check_package.md)
  checks the version. When the built package changed, the version must
  go up and stand in the first heading of `NEWS.md`. It must be a date,
  and in a push not further ahead than needed. The new argument `base`
  is the commit to compare with.
- The shared GitHub workflow `r-package.yml` is now here. pptemplate and
  rwtemplate call it.

## checkit 2026.12.31

- [`check_package()`](https://www.rwhite.no/checkit/reference/check_package.md)
  is new. It runs the static checks of an R package: code lines, words
  in articles, code style, documented functions and the pkgdown
  configuration. It reports every finding of every check, and
  `Rscript -e 'checkit::check_package()'` exits with status 1 when there
  is one.
- [`loc_per_file()`](https://www.rwhite.no/checkit/reference/loc_per_file.md)
  and
  [`words_per_file()`](https://www.rwhite.no/checkit/reference/words_per_file.md)
  moved here from org, with the same results. checkit no longer needs
  org.

## checkit 2026.12.22

- `loc_per_file` takes the new parameter `except`, the paths of the
  files that can have more than `limit` code lines. A file of `except`
  that R cannot parse still fails.
- The rule set `checkit_2026_12_22` replaces `checkit_2026_12_03`. It
  has `except: []` for `loc_per_file`, so `checkit.yml` can set the
  parameter.
- Removed: the rule set `checkit_2026_12_03`. A `checkit.yml` that
  extends it stops, and the message names the sets that are there. Write
  `extends: checkit_2026_12_22`.

## checkit 2026.12.5

- A sequence or a scalar in the key `rules` of the config file replaces
  the parameter of the set whole. Before, the config reader lost a
  sequence that overrides an empty sequence of the set, such as
  `lists_under: []`, with no error. A map still merges key by key.

## checkit 2026.12.4

- A rule MAY report SKIP. At the levels `fail` and `warn` the runner
  keeps it as SKIP, with no fix. The count line holds SKIP only when
  there is one, and
  [`check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.md)
  quits only on FAIL.

## checkit 2026.12.3

- First version: the package frame.
- [`folder_findings()`](https://www.rwhite.no/checkit/reference/folder_findings.md),
  [`folder_report()`](https://www.rwhite.no/checkit/reference/folder_report.md)
  and
  [`check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.md)
  run a registry of rules against a project folder, with the texts of
  the config messages as an argument.
  [`rule()`](https://www.rwhite.no/checkit/reference/rule.md) defines a
  rule, and
  [`compose_rules()`](https://www.rwhite.no/checkit/reference/compose_rules.md)
  joins registries by name.
- [`freeze()`](https://www.rwhite.no/checkit/reference/freeze.md) writes
  the md5 of files to a manifest in md5sum format, with CR LF read as LF
  in `.R` files.
  [`rules()`](https://www.rwhite.no/checkit/reference/rules.md) prints
  and returns the rules of a project folder.
- [`expect_rule_red()`](https://www.rwhite.no/checkit/reference/expect_rule_red.md),
  [`expect_rule_green()`](https://www.rwhite.no/checkit/reference/expect_rule_red.md)
  and
  [`expect_rules_covered()`](https://www.rwhite.no/checkit/reference/expect_rules_covered.md)
  test that each rule of a registry has a red and a green test.
- [`general_rules()`](https://www.rwhite.no/checkit/reference/general_rules.md)
  gives 7 rules that read code: `loc_per_file`, `cyclomatic_complexity`,
  `comment_share`, `no_environment_variables`, `no_local_assign`,
  `no_escape_hatches` and `no_absolute_paths`. Its argument `texts`
  replaces the texts of a rule.
- [`general_rules()`](https://www.rwhite.no/checkit/reference/general_rules.md)
  gives 5 more rules, 12 in all: `rule_set_pinned`, `lower_case_names`,
  `frozen_versions_unchanged`, `changelog_with_code` and
  `gitexclude_not_tracked`. Its argument `texts` also replaces
  `locked_reason`.
- The rule set `checkit_2026_12_03` holds the 12 rules and needs checkit
  2026.12.3 or newer. It is the first set that `checkit.yml` can extend.
- [`default_scope()`](https://www.rwhite.no/checkit/reference/default_scope.md)
  gives the files that the general rules read, and is the default
  `scope` of
  [`folder_findings()`](https://www.rwhite.no/checkit/reference/folder_findings.md).
  It exempts the standard files of an R package, such as `NEWS.md` and
  `NAMESPACE`, from `lower_case_names`, and a manifest never covers
  files under `.git`. The defaults `rules = general_rules()` and `sets`
  (the rule sets of checkit) now work.
- A rule set MAY hold the key `packages`. The runner gives it to each
  rule function with the argument `packages`.
