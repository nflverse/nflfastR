# NA

## This package

### Regression test of `build_nflfastR_pbp()`

The regression test in `tests/testthat/test-build_nflfastR_pbp.R`
compares the pbp of about 100 games with an expected output stored in a
GitHub release. Before working on a failure of this test, read
`data-raw/test_game_selection/README.md`. In short:

- Show the user which columns, games and plays changed (the failure
  message prints the path of a CSV with all differences) and let them
  decide whether the change is intended.
- Never run `data-raw/test_game_selection/update_regression_test.R`
  without `--dry-run` unless the user explicitly asks. It uploads to a
  public release.
- Never update the expected output or loosen tolerances just to make the
  test pass.

### `calculate_stats()`

[`calculate_stats()`](https://nflfastr.com/reference/calculate_stats.md)
was rewritten with data.table (#630, \#631). Before changing it, read
`data-raw/calculate_stats_performance/README.md`: it explains
non-obvious choices (e.g. the output depends on the row order of the
play stats) and how its regression test data are built (no uploads
without `--dry-run` unless the user explicitly asks).

- Check a change with the `calculate_stats` tests and
  `Rscript data-raw/calculate_stats_performance/compare_versions.R <master_dir> . 2023`
  (master vs. this checkout on a full season, output and speed;
  `<master_dir>` is e.g. a `git worktree` of master). Differences of
  doubles within the tolerance of the tests are accepted; anything else
  is a bug until the user decides otherwise.

### Errors of the raw data

Fix single wrong values of the raw data with a patch in
`inst/pbp_patches.dcf`, not with game-specific code in the parser. Read
the section on patches in `.github/CONTRIBUTING.md` first.

### data.table in the `build_nflfastR_pbp()` pipeline

The pipeline passes one data.table through all steps and changes it by
reference. Write idiomatic data.table code, not dplyr code translated
line by line:

- Update the rows of an existing column that meet a condition with
  `dt[cond, col := value]`, not
  `set(dt, j = "col", value = fifelse(cond, value, dt$col))` (the
  `mutate(col = if_else(...))` pattern). The subset assignment only
  writes the matching rows. It is only equivalent if `cond` can’t be
  `NA` where `col` isn’t `NA`, because `fifelse()` writes `NA` there and
  the subset assignment leaves the value unchanged. Keep `fifelse()`
  (and say why in a comment) where that `NA` is intended.
- Create a new column with values in some rows only (`NA` elsewhere)
  with `dt[cond, col := value]` as well. Don’t build a full vector of
  `NA` and fill it.
- Write 0/1 indicators as `as.numeric(cond)`, not `fifelse(cond, 1, 0)`.
- Match character vectors with `%chin%` instead of `%in%` (everywhere in
  the package, also in dplyr code). Keep `%in%` for numbers and
  logicals, and for vectors that can be factors or `NULL` (e.g. user
  input), because `%chin%` errors on them.
- Use `fifelse()`/`fcase()` to compute a new column from two or more
  values, or when all conditions must be evaluated on the original
  values (e.g. swapping teams).
- Put column names used in `[.data.table` into the
  [`utils::globalVariables()`](https://rdrr.io/r/utils/globalVariables.html)
  call at the end of `R/utils.R`.

## Package development

### Key commands

(All these functions have been optimized for agentic use, so they can be
called directly without other arguments.)

``` r

# Executing code
devtools::load_all()
code

# Tests
devtools::test() # all tests
devtools::test(filter = "^{name}") # tests for files starting with {name}
devtools::test_active_file("R/{name}.R") # tests for R/{name}.R
devtools::test_active_file("R/{name}.R", desc = 'blah') # single test with exact description "blah" (no regexp)

# Test coverage
devtools::test_coverage() # all files
devtools::test_coverage_active_file("R/{name}.R") # coverage for R/{name}.R from tests in tests/testthat/test-{name}.R

# Documentation
devtools::document() # redocument package
pkgdown::check_pkgdown() # check website

# Run complete R CMD check
devtools::check()
```

While developing, run only the tests of the R files you change
(`devtools::test_active_file()`, or `devtools::test(filter = ...)` for
several files), plus the regression test of
[`build_nflfastR_pbp()`](https://nflfastr.com/reference/build_nflfastR_pbp.md)
if you change the parser. Run the full suite with `devtools::test()`
before you push (see Git).

### Running R

There are three possible ways to run code, listed in rough order of
desirability:

- If you’re running inside Posit Assistant or otherwise have an
  `executeCode()` tool available, use it to run code in a session that
  the user can also interact with.

- Otherwise, if an R REPL (e.g. `mcp__r__repl` or `btw::run_r`) is
  available, use that. Note that `mcp__r__repl` uses a sandbox that
  blocks network requests and reads/writes outside of the current
  directory.

- Otherwise, use `Rscript -e "code"`. On Windows, `Rscript -e` can
  segfault on multiline or complex code; in that case, write it to a
  temporary `.R` file and run `Rscript path/to/file.R`.

### Code style

- Follow the tidyverse style guide
- Always run `air format .` after generating code. (air is bundled with
  Positron so look there if you can’t otherwise find it.)
- Run `jarl check` on the files you have created. (notify the user if it
  isn’t available on the local machine)
- Use the base pipe operator (`|>`), not the magrittr pipe (`%>%`).
- Use `\() ...` for single-line anonymous functions. For all other
  cases, use `function() {...}`.

### Test style

- Tests for `R/{name}.R` go in `tests/testthat/test-{name}.R`.
- New behavior needs a test only if no existing test would fail when it
  breaks. Check first: the regression tests of
  [`build_nflfastR_pbp()`](https://nflfastr.com/reference/build_nflfastR_pbp.md)
  and
  [`calculate_stats()`](https://nflfastr.com/reference/calculate_stats.md)
  cover most of the parser and the stats, and the tests of `R/{name}.R`
  are in `test-{name}.R`.
- Extend an existing test of the same function before adding a new one,
  and put a new test next to similar ones. Write one test per behavior,
  not one per edge case or bug fix.
- Don’t compute the expected value with the formula of the code under
  test (the test passes even if the formula is wrong). Use known values
  or properties (ordering, bounds, invariants).
- Strive to keep your tests minimal with few comments.
- Never put code in a `test-{name}.R` file outside of a `test_that()`
  block. Instead, use `tests/testthat/helpers.R` or
  `tests/testthat/helper-{name}.R`.
- Avoid `expect_true()` and `expect_false()` in favor of a specific
  expectation with a better failure message. A few expectations in newer
  releases that you might not know about are `expect_all_true()`,
  `expect_all_equal()`, and `expect_r6_class()`.
- When testing errors and warnings:
  - Only use `expect_error()` or `expect_warning()` if the error or
    warning has a known class.
  - Generally, prefer `expect_snapshot(error = TRUE)` for errors and
    `expect_snapshot()` for warnings because these allow the user to
    review the full text of the output.
- Avoid the `.package` argument to `local_mocked_bindings()`; this
  modifies the namespace of another package, which is not good practice.
  Instead create a mockable version of the function in the current
  package. See `?local_mocked_bindings` for more details.

### Documentation

- Every user-facing function should be exported and have roxygen2
  documentation.
- Internal functions should not have roxygen documentation.
- Wrap roxygen2 comments to 80 characters.
- Whenever you add a new (non-internal) documentation topic, also add
  the topic to `_pkgdown.yml`.
- Always re-document the package after changing a roxygen2 comment.
- Use
  [`pkgdown::check_pkgdown()`](https://pkgdown.r-lib.org/reference/check_pkgdown.html)
  to check that all topics are included in the reference index.

### `NEWS.md`

- Every user-facing change should be given a bullet in `NEWS.md`.
- Changes that shouldn’t get a bullet:
  - Small documentation changes.
  - Internal refactorings.
  - Fixes to bugs introduced in the current dev version.
- Each bullet should briefly describe the change to the end user and
  reference the PR that makes the change in parentheses, e.g. `(#688)`.
- A bullet can consist of multiple sentences but should not contain any
  newlines (i.e. DO NOT line wrap).
- If the change is related to a function, put the name of the function
  early in the bullet.
- Use the number of the PR, not of the issue it fixes. It is only known
  once the PR is open, so add it right after opening the PR.
- Only include a GitHub username if the PR was created by someone who
  isn’t an author.
- Order bullets alphabetically by function name. Put all bullets that
  don’t mention function names at the beginning.

## Specialized skills

This project uses skills from
[posit-dev/skills](https://github.com/posit-dev/skills). Claude Code
offers to install them from `.claude/settings.json` when the folder is
trusted. Other agents install them with
`npx skills add posit-dev/skills --skill <name>`. If a skill named below
isn’t available, tell the user how to install it instead of working
without it.

- Writing or changing tests? Use the `r-testthat` skill (the test style
  above takes precedence).
- Deprecating, superseding or renaming a function or argument? Use the
  `r-lifecycle` skill.
- Writing messages, warnings or errors with cli? Use the `r-cli` skill.
- Adding input checking to an existing function or writing a new
  exported function? Read `usethis::learn_tidy_skill("arg-checking")`.
- Preparing a CRAN release or checking CRAN results? Use the
  `create-release-checklist`, `r-cran-extrachecks` and `r-cran-status`
  skills.
- Reviewing a change? Use the `critical-code-reviewer` skill, and the
  `review-testing` skill for its tests.
- Creating a PR or addressing review comments? Use the `pr-create`,
  `pr-threads-address` and `pr-threads-resolve` skills.

## Git

- If the user asks you to commit, use markdown in the commit message,
  and don’t line wrap.
- If the commit fixes an issue, include `Fixes #num.` on its own line.
- If a change affects the output data (pbp, stats, model output), bump
  the development version in `DESCRIPTION` (e.g. `6.0.0.9002` to
  `6.0.0.9003`, with `usethis::use_version("dev")`) in the same PR. The
  built data store the nflfastR version (attribute `nflfastR_version`),
  so each version must identify exactly what code built them.
- Only push when the user explicitly requests it, and run the full test
  suite (`devtools::test()`) first. Don’t push if a test fails, unless
  the user decides so.

## Writing

- Use sentence case for headings.
- Use US English.

### Proofreading

If the user asks you to proofread a file, act as an expert proofreader
and editor with a deep understanding of clear, engaging, and
well-structured writing.

Work paragraph by paragraph, always starting by making a TODO list that
includes individual items for each top-level section.

Fix spelling, grammar, and other minor problems without asking the user.
Label any unclear, confusing, or ambiguous sentences with a FIXME
comment.

Only report what you have changed.
