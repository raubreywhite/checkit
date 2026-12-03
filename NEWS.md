# checkit 2026.12.3

- First version: the package frame.
- `folder_findings()`, `folder_report()` and `check_folder()` run a registry of rules against a project folder, with the texts of the config messages as an argument. `rule()` defines a rule, and `compose_rules()` joins registries by name.
- `freeze()` writes the md5 of files to a manifest in md5sum format, with CR LF read as LF in `.R` files. `rules()` prints and returns the rules of a project folder.
- `expect_rule_red()`, `expect_rule_green()` and `expect_rules_covered()` test that each rule of a registry has a red and a green test.
- `general_rules()` gives 7 rules that read code: `loc_per_file`, `cyclomatic_complexity`, `comment_share`, `no_environment_variables`, `no_local_assign`, `no_escape_hatches` and `no_absolute_paths`. Its argument `texts` replaces the texts of a rule.
