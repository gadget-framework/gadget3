# Notes for agents working on gadget3

## Working with the maintainer

* Only commit when asked, and never push: the maintainer pushes.
* Leave uncommitted changes you didn't make alone (e.g. a local `Makefile` tweak). Check `git status`
  before switching branches or rebasing. If the tree isn't clean, do history edits in a separate
  worktree (`git worktree add`) rather than carrying someone else's edits across branches.
* Don't run long test suites unless asked. They take a long time, and `make install` (which every
  test target runs first) replaces the gadget3 in the system R library, which other projects on
  the machine use. To try a branch without touching that, install into a scratch library with
  `R CMD INSTALL -l <dir> .` and run with `R_LIBS=<dir>`.

## Commits and history

* Subject is `<area>: <Summary>`, with a single area: where the crux of the change is. That's
  usually the R file's basename without `.R` (`aab_env`, `action_spawn`, `likelihood_distribution`),
  `DESCRIPTION`, `tests/...` or `inttest/...`. Don't join several areas with ` / `: the tests, docs
  and callers that support the change don't need naming. Use a broader area (e.g. `likelihood`)
  when no one file is at the crux.
* The body explains *why*, wrapped at ~72 columns, with concrete examples (e.g. "with weights in kg,
  predicted numbers of 1.5cm fish are 20x too low"). When a change revisits or reverses earlier
  work, name the earlier commit by its short hash.
* Each commit should be self-contained. Tests and Rd changes for a behaviour change belong in the
  same commit as the change, not in a separate "add tests" commit. Unrelated fixes found along the
  way go at the start of the series.
* A branch for a PR ends with:
  1. `baseline: Baseline for <branch or #PR>`, regenerated output only (see below)
  2. `NEWS: News for #<PR>`, one line in `NEWS.md` under the current `-999` version, ending
     ` - #<PR>`, in "New features", "Bug fixes" or "Breaking changes". It's added once the PR
     number is known and CI has passed, so end the subject with ` [skip ci]`
* Rework a series with fixups, not new commits on top: `git commit --fixup=<sha>` then
  `GIT_SEQUENCE_EDITOR=: git rebase -i --autosquash <base>` (interactive editors aren't
  available). After a reorder that should be tree-neutral, check `git diff <old-head> <new-head>`
  is empty.
* After any change that alters generated code, regenerate the baseline commit, and rebase it to
  stay at the end of the series. Reordering and rewording commits doesn't need a new baseline.

## Code layout

* `R/aab_env.R` holds the functions that model code can call (`g3_env`), each defined with
  `g3_native(r = ..., cpp = ...)` so that R and TMB behave the same. Change both halves together,
  and say what each function is for in its comment.
* Documentation is hand-written Rd in `man/`; there is no roxygen. Each `g3_env` function gets its
  own `\section{}` in `man/aab_env.Rd`. When behaviour visible to users changes, update the
  relevant Rd file in the same commit.
* Comments: `# NB: ...` for a non-obvious reason or caveat, with continuation lines indented to
  line up after `NB: `. Comments say why code is the way it is. Don't write comments that narrate
  the change ("now uses ...") or describe what a test is for ("Pins current behaviour").
  Re-wrap a comment after editing it.

## Numerical guards (see `man/aab_env.Rd`)

Choose the guard for its purpose, as they behave very differently near 0:

* `avoid_zero()`: smooth clamp to positive, floor of log(2) / 1e3, and inflates values below
  ~0.01. Use it for clamping (growth increments, standard deviations, other parameters used as
  divisors). Don't use it for dividing by totals or guarding log(), because results then depend
  on the model's units.
* `avoid_zero_div()`: for dividing by a total of non-negative values. It's exact, giving 1 only
  where the total is exactly 0.
* `avoid_zero_log()`: guards `log()` of *model* values. Observations are constant, so use plain
  `log()` on them, and let non-finite values be dropped (e.g. `regression_linear()` ignores them).
* `normalize_vec()` intentionally keeps the `avoid_zero()` floor (see its NB comment).

Changes here move existing model fits. Note that in NEWS, and describe the effect in the commit
message.

## TMB

* gadget3 defaults to `framework = "TMBad"`. `CppAD::CondExp*()` works under both frameworks, but
  TMBad evaluates *both* branches: a 0/0 in the branch that isn't used still makes the gradient
  NaN. Put the condition on the divisor, not on the result of the division.
* `notes/tmb-gotchas.Rmd` has more quirks. Add to it when you find a new one.
* A value that's fine in R can still give a NaN gradient in TMB, which `ut_tmb_r_compare2()`
  checks for (see below).

## Tests

* Unit tests are `tests/test-<R file>[-<topic>].R`, using `unittest` (`ok_group()`, `ok()`,
  `ut_cmp_equal()`, `ut_cmp_identical()`, `ut_cmp_error()`). Run one with
  `make install && Rscript tests/test-foo.R`, prefixed with e.g. `G3_TEST=rtmb:tmb` to also compare
  against RTMB & TMB.
* Compare R and TMB output with `gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params)`:
  * `G3_TEST` lists the backends to compare with, separated by `:`. It runs when `G3_TEST`
    includes `tmb`, or `tmb2` for comparisons with `test_level = 2`: extra edge cases that only
    the full run needs. `gadget3:::ut_test_backend("tmb")` reads it for tests' other TMB checks.
  * It also checks the TMB gradient is finite, unless there are random effects. If a test
    deliberately sits where the gradient isn't defined, pass `test_gr = FALSE` and say why in an
    `NB:` comment.
  * TMB needs at least one parameter with `optimise = TRUE`. In tests with no likelihood, add
    `gadget3:::g3l_test_dummy_likelihood()` to the actions.
  * It also compares R with the same actions under RTMB (`g3_to_rtmb()`), via
    `gadget3:::ut_rtmb_r_compare()`, when `G3_TEST` includes `rtmb`, whether or not the TMB
    comparison runs. RTMB compares at every `test_level`, as taping is quick. Call
    `ut_rtmb_r_compare()` directly for RTMB-specific tests, e.g. with `points` to check the tape
    follows branches as parameters change.
* Expected values are hand calculations in R, not values copied from the model's output. When a
  fix changes results, update the hand calculation to match the new semantics.
* `make` targets:
  * `make test`: unit tests, R only (parallel, stops at the first failure)
  * `make test G3_TEST=rtmb`: unit tests, also comparing against RTMB. Quick, as RTMB doesn't
    compile anything
  * `make test G3_TEST=tmb`: unit tests, also comparing against TMB
  * `make inttest`: integration tests (including gadget2 comparisons), then vignettes with TMB
  * `make test inttest vignettes G3_TEST=rtmb:tmb:tmb2`: the full run, needed before a series is
    done
  * A failure shows as `not ok` in the output, and a passing file ends `# Looks like you passed`.

## Baselines

The baseline is regenerated output that is committed, so that changes to generated code show up in
review:

* `inttest/codegeneration*/` (`ling.R`, `ling.cpp`, `model.R`, `model.cpp`) are written by
  `make inttest`.
* `baseline/*.cpp` are written by the vignettes when `G3_TEST` includes `tmb`, via
  `vignette_base_dir()`. `baseline/*.params` are only written if missing.

Commit only these files in the `baseline:` commit. If the full run leaves them unchanged, the
existing baseline commit is still current.
