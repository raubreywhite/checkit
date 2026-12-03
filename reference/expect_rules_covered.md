# Test that each rule of a registry has a red and a green test

`expect_rules_covered()` is one testthat expectation. It fails when a
rule of the registry `rules` has no record of
[`expect_rule_red()`](https://www.rwhite.no/checkit/reference/expect_rule_red.md)
or no record of
[`expect_rule_green()`](https://www.rwhite.no/checkit/reference/expect_rule_red.md)
in this R session. The failure message names each of these rules.

## Usage

``` r
expect_rules_covered(rules)
```

## Arguments

- rules:

  The registry: a named list of
  [`rule()`](https://www.rwhite.no/checkit/reference/rule.md) entries.

## Value

The names of the rules, invisibly.

## Details

Call it in the test file whose name sorts last, such as
`test-zzz_rule_coverage.R`. testthat runs the test files in the order of
their names, in one R session, so that file sees the records of all the
others.

## See also

Other test helpers:
[`expect_rule_red()`](https://www.rwhite.no/checkit/reference/expect_rule_red.md)

## Examples

``` r
# In tests/testthat/test-zzz_rule_coverage.R of a package:
# test_that("each rule has a red and a green test", {
#   checkit::expect_rules_covered(my_rules())
# })
```
