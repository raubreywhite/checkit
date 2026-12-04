# checkit

# checkit

checkit runs rules against the files of a project folder. Each finding
names the rule, the file and the fix. checkit holds the runner and the
general rules that apply to any project. Another package MAY add its own
rules to them.

This version holds the runner, the rule-set reader,
[`freeze()`](https://www.rwhite.no/checkit/reference/freeze.md), the
test helpers and the general rules.

## Installation

``` r
pak::pak("raubreywhite/checkit")
```
