# Package index

## Check an R package

- [`check_package()`](https://www.rwhite.no/checkit/reference/check_package.md)
  : Check the source of an R package
- [`certify()`](https://www.rwhite.no/checkit/reference/certify.md) :
  Check a package on this computer, so that GitHub can skip R CMD check
- [`loc_per_file()`](https://www.rwhite.no/checkit/reference/loc_per_file.md)
  : Count the code lines in R files
- [`words_per_file()`](https://www.rwhite.no/checkit/reference/words_per_file.md)
  : Count the authored words in text files

## Run the rules

- [`check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.md)
  : Check a project folder against its rules
- [`folder_findings()`](https://www.rwhite.no/checkit/reference/folder_findings.md)
  : The findings of the rules for a project folder
- [`folder_report()`](https://www.rwhite.no/checkit/reference/folder_report.md)
  : The lines that check_folder() prints
- [`rules()`](https://www.rwhite.no/checkit/reference/rules.md) : Print
  the rules that check a project
- [`checkit_messages()`](https://www.rwhite.no/checkit/reference/checkit_messages.md)
  : The texts of the config messages of checkit

## Define the rules

- [`rule()`](https://www.rwhite.no/checkit/reference/rule.md) : Define a
  rule
- [`compose_rules()`](https://www.rwhite.no/checkit/reference/compose_rules.md)
  : Compose registries of rules
- [`general_rules()`](https://www.rwhite.no/checkit/reference/general_rules.md)
  : The general rules of checkit
- [`default_scope()`](https://www.rwhite.no/checkit/reference/default_scope.md)
  : The default scope of the general rules

## Freeze files

- [`freeze()`](https://www.rwhite.no/checkit/reference/freeze.md) :
  Freeze files with a manifest of their md5

## Test the rules

- [`expect_rule_red()`](https://www.rwhite.no/checkit/reference/expect_rule_red.md)
  [`expect_rule_green()`](https://www.rwhite.no/checkit/reference/expect_rule_red.md)
  : Test that a rule fails or passes
- [`expect_rules_covered()`](https://www.rwhite.no/checkit/reference/expect_rules_covered.md)
  : Test that each rule of a registry has a red and a green test
