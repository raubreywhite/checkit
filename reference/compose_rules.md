# Compose registries of rules

`compose_rules()` joins registries, each a named list of
[`rule()`](https://www.rwhite.no/checkit/reference/rule.md) entries. An
entry of a later registry replaces the entry of the same name of an
earlier registry.

## Usage

``` r
compose_rules(...)
```

## Arguments

- ...:

  Registries: named lists of
  [`rule()`](https://www.rwhite.no/checkit/reference/rule.md) entries.

## Value

A named list of
[`rule()`](https://www.rwhite.no/checkit/reference/rule.md) entries.

## Details

The result holds each name once, in the order in which the names first
appear. Use `compose_rules()`, not
[`c()`](https://rdrr.io/r/base/c.html):
[`c()`](https://rdrr.io/r/base/c.html) keeps both entries of a name, and
`[[` then returns the first.

## See also

Other runner:
[`check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.md),
[`checkit_messages()`](https://www.rwhite.no/checkit/reference/checkit_messages.md),
[`default_scope()`](https://www.rwhite.no/checkit/reference/default_scope.md),
[`folder_findings()`](https://www.rwhite.no/checkit/reference/folder_findings.md),
[`folder_report()`](https://www.rwhite.no/checkit/reference/folder_report.md),
[`general_rules()`](https://www.rwhite.no/checkit/reference/general_rules.md),
[`rule()`](https://www.rwhite.no/checkit/reference/rule.md),
[`rules()`](https://www.rwhite.no/checkit/reference/rules.md)

## Examples

``` r
pass <- function(path, files) {
  return(data.frame(
    rule = character(0),
    status = character(0),
    path = character(0),
    detail = character(0)
  ))
}
old <- checkit::rule(pass, "the old text", "fix it")
new <- checkit::rule(pass, "the new text", "fix it")
both <- checkit::compose_rules(list(a = old), list(a = new))
both[["a"]]$pass_detail
#> [1] "the new text"
```
