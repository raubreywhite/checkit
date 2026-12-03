# Changelog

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
