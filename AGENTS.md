# Project
This project originated from work described in the paper, "Success
with Style: Using Writing Style to Predict the Success of Novels",
presented at the EMNLP conference in 2013. The dataset will continue
to evolve from the original both in "tidiness" and magnitude.

The project uses the R language, almost exclusively. Python extensions
are permissible when like facilities are not available in R.  The
coding style leans towards functional coding (e.g., pipelines and
closures) and should shy away from metaprogramming for the sake of
simplicity.

Version 1.03 was published in 2019.
At least one new version will be published before the end of 2026.

Recommended reading: README.md, TODO.md and the project's source code files.

# Engineering Standards (non-negotiable)

## Scope discipline
* One work item per iteration (one function or one tight cluster).
* Prefer small diffs; avoid drive-by refactors.
* Write acceptance criteria that are testable.

## Correctness discipline
* Validate inputs early; fail fast with actionable messages.
* Preserve backward compatibility but **not** at the expense of  justifiable improvements.
* As the dataset evolves, at each significant milestone (e.g., a schema or sample-size change),
the code to reproduce the dataset is tracked in committed in the project's git repo and labeled.
* Make behavior deterministic (tests should pass on any machine).

## Testing discipline
* Every bug fix gets a regression test.
* New behavior must be tested on happy path + edge cases.
* Prefer stable assertions (values/classes) over brittle message snapshots.
* Keep tests small and local; avoid heavy fixtures unless they pay for themselves.

## API and UX discipline
* Use explicit namespacing in production code (pkg::fun).
* Errors should say: what happened, why, and what to do next.

## Package hygiene discipline
* Keep roxygen docs current; examples should run.
* Treat devtools::check() as a gate, not a suggestion.
* Track dependency intent: Imports (runtime) vs Suggests (tests/vignettes/optional).

## Git workflow

Three levels, only two of which ever move:

| ref | written by | advances by |
| --- | --- | --- |
| `master` | the PR button | fast-forward from `dev`, `check` green |
| `dev` | `--ff-only` merges of feature branches | never a commit of its own |
| `feat/…`, `fix/…`, `docs/…` | you | rebased onto `dev` before merging |

`master` is protected on GitHub: the `check` status is required, a PR is
required (zero approving reviews, so a solo PR is not deadlocked on
self-approval), admins are included, and force-pushes and deletions are
refused. Verify with
`gh api repos/{owner}/{repo}/branches/master/protection`. When the protection
is inconvenient, change the commit, not the protection.

**Never commit on `dev`.** A "quick fix on dev" is a one-commit feature
branch:

```bash
git switch -c fix/the-thing dev
# ... commits ...
git rebase dev                 # only if dev has moved meanwhile
git switch dev
git merge --ff-only fix/the-thing
```

If that merge refuses, `dev` and the feature have diverged: rebase the
feature, do not merge it. `--ff-only` is what keeps the history linear and
the only thing that reports when it stops being linear. Same at the top:
`master` only ever fast-forwards, so the commits CI checked are the commits
that land.

`dev` is pushed at checkpoints, not on every merge: after a feature lands,
before rebasing onto `master`, before opening the `dev` → `master` PR, and
before stepping away from the machine — until then the remote is not a
backup. CI runs on the tip only, so a batch of merges gets one `check`
covering the end state; a broken intermediate commit is invisible to it and
only surfaces when bisecting.

Releasing: PR `dev` → `master`, merged with **rebase** — never a merge commit,
never a squash — then resync:

```bash
git fetch --prune
git switch dev
git reset --hard origin/master
git push --force-with-lease origin dev
```

That reset rewrites `dev`'s SHAs: the one force-push this workflow allows, and
only with `--force-with-lease`. It also **discards any commit on `dev` that
`master` does not have** — land every feature before releasing, or it is gone.
Never force-push `master`; the protection refuses it and so should you.

`archive/targets-package-revision` is an annotated tag on the 41-commit
pre-squash history, kept because it records how the architecture revision was
done. Do not delete it, and do not merge from it.

## Setup

```bash
# one-time: point the pipeline at the "golden" archive
cp .env.example .env
```

Then, from the base directory:

```r
library(targets)
tar_make()
```

The archive's SHA-256 is pinned in `_targets.R`; `fetchRawData()`
verifies it before unpacking, so a moved or re-cut archive aborts
rather than silently changing the corpus.

## Testing

Four levels, cheapest first. Use the light ones while developing; the full
check is the gate before publishing a release. The `Makefile` wraps them so
the Rd regeneration cannot be forgotten (see the `man/` note below).

0. Hygiene, milliseconds:

```bash
make lint   # tracked text files are LF-only, no trailing blanks
```

`R CMD check` inspects neither line endings nor trailing blanks, so this runs
first in CI as well. It has already paid for itself: a CSV shipped CRLF and
several docs carried stray spaces, and the check was green through all of it.

1. Fast loop, seconds:

```bash
make test   # pkgload::load_all(); testthat::test_dir("tests/testthat")
```

For a single file, call the equivalent directly:

```r
pkgload::load_all()
testthat::test_file("tests/testthat/test-theThing.R")
```

2. Package check, vignettes built once but not re-built — measured **6m50.8s**
   with `0 errors | 0 warnings | 0 notes` (2026-11-06):

```bash
make check  # roxygen2::roxygenise() then devtools::check(...)
```

Equivalent to:

```r
devtools::check(
  document = FALSE,
  args = c("--no-manual", "--no-build-vignettes")
)
```

`R CMD build` still knits the vignettes, so `inst/doc` is populated and the
check does not report the missing-`inst/doc` warnings. The flag passed to
`R CMD check` only skips "checking re-building of vignette outputs", which is
the second, redundant execution of the vignette code. So this level runs every
test, example, Rd, namespace and dependency check **and** the vignettes'
modelling code, and it can reach 0/0/0.

> Two measurements disagree, deliberately recorded rather than averaged away.
> The 2026-11-06 pre-fix run took **36m59s** with `build_args =
> c("--no-build-vignettes")` as well; that variant skips building the
> vignettes, necessarily reports two `inst/doc` WARNINGs, and so cannot be a
> 0-warning run. The post-fix `make check` above, on the same machine a few
> hours later, took 6m50.8s. The cause of the 30-minute difference was not
> established (machine load or package-install cache is the obvious
> candidate). Treat 6–40 minutes as the range and read the run's own
> `Duration:` line rather than budgeting from a guess.
>
> Measured again on gpu-box, 2026-11-19 and 2026-11-20, five `make check`
> runs: `Duration:` 13m25s–15m50s, and 27–30 minutes wall clock. `Duration:`
> covers `R CMD check` only; the `R CMD build` before it knits the vignettes
> (glmnet.Rmd ~5.5–6 min, novels-text-vectorization.Rmd ~5 min) and is not
> included. So `make check` is not the quick level it looks like: both it and
> `make check-full` run the vignette code once, and budget half an hour.

3. Full gate, vignettes rebuilt:

```bash
make check-full  # roxygen2::roxygenise() then devtools::check(document = FALSE)
```

Must end `0 errors | 0 warnings | 0 notes`. The only difference from level 2 is
that checks re-build the vignette outputs, so the vignette code runs a second
time and the tarball is verified the way a consumer receives it. Measured
**7m39.1s** (2026-11-06, vignette re-build 301s) — only ~50s longer than level 2,
because both modes run the vignette code once and the reported duration covers
`R CMD check`, not the preceding `R CMD build`. Run it before
merging or publishing, and always when `R/`, `DESCRIPTION`, `man/` or
`vignettes/` change.

`make check-full` passes `--no-manual` because this machine has no LaTeX
installation (`Sys.which("pdflatex")` is empty), and without the flag the PDF
manual check fails for that reason alone. On a machine with LaTeX, drop the
flag for a release — that is the only part of the CRAN check the wrapper does
not cover.

**`man/` is git-ignored**, so `document = FALSE` checks whatever Rd files
happen to be on disk. After changing roxygen comments, run `make document`
(or `devtools::document()`) first or the check reports stale codoc mismatches
that do not exist in the source. `make check` and `make check-full` do this
for you; `devtools::check()` called by hand does not.

**Rule:** levels 0-2 while iterating on a feature; level 3 before merging
or publishing, and always when `R/`, `DESCRIPTION`, `man/` or `vignettes/`
change. Never delete a vignette, or disable it permanently, to make level 3
pass — a failing vignette is a failing pipeline.

`data/novels.rda` is git-ignored and produced by the pipeline, not by the
package build: `make data` (i.e. `targets::tar_make()`) regenerates it. A
check run on a fresh clone without it fails in the tests and vignettes that
load the corpus.

## Dependencies

`DESCRIPTION` declares *which* packages: Imports (runtime), Suggests (tests,
vignettes) and `Config/Needs/dev` (devtools, roxygen2, renv, and tarchetypes
for the pipeline). `renv.lock` pins *which versions*, with the R version and
the repository: 149 packages, R 4.6.2. The project is **not** an renv
project (no `.Rprofile`, no private library); the lockfile is read only
when a machine is deliberately brought in line with it:

```r
renv::restore(lockfile = "renv.lock", library = .libPaths()[1], prompt = FALSE)
```

On the Pi, use the serial-build settings in OPERATIONS.md section B, step 5;
a parallel build there has rebooted the machine.

CI's required `check` installs exactly the lockfile, so a red `check` means
the commit broke something, never that CRAN moved. The weekly `latest`
workflow (not required) runs the same check against the newest CRAN
packages and lists every package that differs from the lockfile in its run
summary.

### Upgrading dependencies

Deliberately, on a `chore/` branch, one batch at a time:

1. **See what moved.** The latest `latest` run's summary, or locally a
   `make lock` and its `git diff renv.lock` (then `git checkout renv.lock`).
   A red `latest` names the package that would break the project: upgrade
   around it, or fix the code first, on its own branch.
2. **Upgrade the local library**, all of it (`update.packages(ask = FALSE)`)
   or named packages (`install.packages(c(...))`).
3. **Prove nothing changed that should not.** `make test`, then
   `make check-full` ending `0 errors | 0 warnings | 0 notes`, then the full
   pipeline **from scratch** and `targets::tar_read(cv_baseline_check)`: no
   `alpha` may sit `beyond` two standard errors of `baselines/cv_summary.csv`.
   `targets` does not treat an upgraded package as a reason to rebuild, so a
   plain `tar_make()` replays the cached results and compares them with
   themselves (it did, on the first batch). Invalidate first:
   `targets::tar_invalidate(tidyselect::everything()); targets::tar_make()`,
   about 13 minutes on gpu-box serially (2026-11-20) or about 3 with
   `NOVELS_WORKERS=12` in `.env` (2026-12-03, `bench/README.md`), then confirm `cv_summary`'s
   `tar_meta()` time is today's. A result that moves is a
   finding, not noise: record it in CHANGELOG.md, do not lock it in silently.
4. **`make lock`** and review the diff: only the intended packages and their
   dependencies, and the R version only if R itself was upgraded.
5. **Commit `renv.lock`** with the list of upgrades and the evidence from
   step 3 in the message, and merge as usual; CI's `check` then runs on the
   new versions.
6. **Collectors** need only the Imports: after resetting the Pi's checkout,
   re-run its restore (OPERATIONS.md section B, step 5).

Keep a lockfile change out of unrelated commits. The first batch, 2026-11-20:
`sass` 0.4.10 → 0.5.0, `shiny` 1.14.0 → 1.15.0, `targets` 1.12.0 → 1.12.1, and
`watcher` 0.2.2 (new, imported by shiny 1.15). Evidence: 471 tests pass;
`make check-full` 0/0/0 (16m14s); all 217 targets rebuilt from scratch in
13m17s, every `alpha` within 2.2e-16 of the baseline.

## Build

```bash
# TODO: add build command (e.g., npm run build)
```
