# The texts of the config messages of checkit

`checkit_messages()` gives the default `messages` argument of
[`folder_findings()`](https://www.rwhite.no/checkit/reference/folder_findings.md).
A package that runs its own rules passes its own list with the same
names.

## Usage

``` r
checkit_messages()
```

## Value

A named list of five strings:

- `program`: the name in the error about an unknown rule set.

- `version`: the version in that error.

- `check_function`: the function in the error about an unknown rule and
  in the error about a missing config file.

- `help`: the help topic in the error about a missing config file.

- `starter_line`: the one line of a new config file.

## See also

Other runner:
[`check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.md),
[`compose_rules()`](https://www.rwhite.no/checkit/reference/compose_rules.md),
[`default_scope()`](https://www.rwhite.no/checkit/reference/default_scope.md),
[`folder_findings()`](https://www.rwhite.no/checkit/reference/folder_findings.md),
[`folder_report()`](https://www.rwhite.no/checkit/reference/folder_report.md),
[`general_rules()`](https://www.rwhite.no/checkit/reference/general_rules.md),
[`rule()`](https://www.rwhite.no/checkit/reference/rule.md),
[`rules()`](https://www.rwhite.no/checkit/reference/rules.md)

## Examples

``` r
checkit::checkit_messages()$check_function
#> [1] "check_folder()"
```
