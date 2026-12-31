# checkit

checkit runs rules against the files of a project folder. Each finding names the rule, the file and the fix. checkit holds the runner and the general rules that apply to any project. Another package MAY add its own rules to them.

This version holds the runner, the rule-set reader, `freeze()`, the test helpers and the general rules. It also holds `check_package()`, which runs the static checks of an R package.

## Installation

```r
pak::pak("raubreywhite/checkit")
```

## Check an R package

Run this in the folder of the package. It prints every finding, and it exits with status 1 when there is one. The help page `?check_package` tells what it checks and how to allow an exception.

```
Rscript -e 'checkit::check_package()'
```

`certify()` also runs `R CMD check`, and writes a git note that lets GitHub skip `R CMD check`. The help page `?certify` tells how to use it, and how to install the hook that checks each push.

The shared workflow `.github/workflows/r-package.yml` runs the same checks on GitHub and builds the website. A package calls it through pptemplate or rwtemplate.
