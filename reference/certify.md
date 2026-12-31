# Check a package on this computer, so that GitHub can skip R CMD check

`certify()` runs the static checks and `R CMD check` on the last commit
of a package. When all pass, it writes a git note on that commit.

## Usage

``` r
certify(path = ".", strict_numbers = FALSE)
```

## Arguments

- path:

  The folder of the package, which is the top folder of its git
  repository.

- strict_numbers:

  If `TRUE`, the tests run once more with the arithmetic of an older
  processor (`OPENBLAS_CORETYPE=Prescott`). A test that is too strict
  about rounding then fails. This has an effect only when R uses
  OpenBLAS.

## Value

The SHA of the commit, invisibly. When a check fails, the function stops
with an error and writes no note.

## Details

The function checks the commit, not the files in your folder. When a
file has a change without a commit, it tells you that the change is not
certified, and it continues.

These are the steps, each with the inputs that the package gives to the
shared workflow:

1.  [`check_package()`](https://www.rwhite.no/checkit/reference/check_package.md).

2.  The dependencies that the package declares go into an empty library.

3.  `R CMD check` runs with that library, the packages that come with R,
    and an empty home folder. A note, a warning or an error is a
    failure.

The function needs what
[`check_package()`](https://www.rwhite.no/checkit/reference/check_package.md)
needs. checkit must come from GitHub, because the note names its commit.

## How to use it

**Install the hook.** These commands copy it to `~/.git-hooks`. It then
runs for every repository when that is the shared hook folder of git
(`git config --global core.hooksPath ~/.git-hooks`). Copy it again after
an update of checkit.

    hook=$(Rscript -e 'cat(system.file("hooks/pre-push", package = "checkit"))')
    install -m 755 "$hook" ~/.git-hooks/pre-push

**Push.** Use `git push` as before. The hook runs
[`check_package()`](https://www.rwhite.no/checkit/reference/check_package.md)
on the last commit of each branch or tag that you push, and a finding
stops the push. `git push --no-verify` pushes without the hook. The hook
does nothing in a repository that does not call the shared workflow.
Without the internet or checkit it tells you so, and the push continues.

**Certified push.** Commit, certify, then push:

    Rscript -e 'pak::pak("raubreywhite/checkit")'
    Rscript -e 'checkit::certify()'
    git push

With `git config --global checkit.certify true`, the hook calls
`certify()` itself for the commit that is checked out. A failed check
stops the push. When the computer cannot certify, for example without a
system package, the push continues and GitHub runs every check. GitHub
closes a push over SSH when nothing comes for 6 minutes, so add
`ServerAliveInterval 30` for the host github.com to `~/.ssh/config`.

The hook pushes the note with the commit. GitHub then skips
`R-CMD-check`. It always runs `static-checks`, with the version check,
and it builds the website. It skips `R-CMD-check` only when all of these
are true:

- The note is on the commit that you push, and names that commit. An
  amended or rebased commit needs a new note. A note that git combined
  from two notes does not count.

- The note names the commit of checkit that the workflow uses.

- The event is a push, and `raubreywhite` is the one who pushes.

**What a collaborator sees.** Nothing changes: GitHub runs every check
for their pushes and for every pull request. A certified push shows
`R-CMD-check` as skipped, and the summary of the job `static-checks`
shows the note. `git fetch origin refs/notes/checkit:refs/notes/checkit`
gets the notes, and `git notes --ref=checkit show` prints that of the
last commit.

## See also

Other package checks:
[`check_package()`](https://www.rwhite.no/checkit/reference/check_package.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs the internet, and writes a git note
checkit::certify()
} # }
```
