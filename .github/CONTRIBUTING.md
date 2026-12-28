# Contributing to foodmatchr

Thank you for helping to improve foodmatchr. This guide explains how to report a
problem, how changes are made, and where things live in the package. Everyone
taking part agrees to follow the [code of conduct](CODE_OF_CONDUCT.md).

## Reporting a problem or asking a question

Open an [issue](https://github.com/nicholustintzaw/foodmatchr/issues) with:

* what you did, what you expected and what happened;
* a **small reproducible example** that runs on the package's synthetic data
  (`system.file("extdata", "examples", package = "foodmatchr")`) or on a few
  made-up food names;
* the output of `sessionInfo()` and `packageVersion("foodmatchr")`.

**Never attach real project data** to an issue or a pull request: no food lists,
reference databases, review workbooks, survey records or anything that could
identify a person or a household. The repository holds code, lexicon tables and
synthetic examples only (see "Data policy" in the README).

## How changes are made

Every change is traceable from an issue to a commit:

1. **Issue first.** Open (or pick) an issue that describes the change and why
   it is needed. Larger changes are discussed in the issue before any code is
   written.
2. **One branch per issue**, created from an up-to-date `main` and named by the
   kind of change:

   | Prefix | Use for |
   |---|---|
   | `fix/` | a bug or a check failure |
   | `docs/` | documentation, examples, vignettes |
   | `feature/` | a new function or option |
   | `refactor/` | internal restructuring with no change in output |
   | `api/` | a change to a function name, argument or output (breaking) |
   | `style/` | code style only |
   | `chore/` | package infrastructure (DESCRIPTION, CI, build files) |

3. **Before committing**, on the branch:
   * add a line to `NEWS.md` under the development version, ending with the
     issue number, e.g. `(#12)`;
   * run the tests: `testthat::test_local()` (or install the package and run
     `testthat::test_dir("tests/testthat")`), with no failures;
   * run `R CMD check` (e.g. `devtools::check()`, or `R CMD build` then
     `R CMD check` on the tarball), with no errors or warnings;
   * when a change should not alter any output, compare the output before and
     after on the example data and say so in the commit message.
4. **Commit and pull request.** Write a short summary line and a description of
   what changed and why; end it with `Closes #<issue number>` so the issue is
   closed when the change reaches `main`. Open a pull request into `main` and
   wait for the GitHub Actions checks (R-CMD-check) to pass before merging.

## Where things live

* **Functions:** `R/`. Documentation is written as roxygen comments above each
  function; run `roxygen2::roxygenise()` after changing them. Do not edit `man/`
  or `NAMESPACE` by hand.
* **Tests:** `tests/testthat/`, one file per topic (`test-facets.R`,
  `test-review.R`, ...). A new function or option comes with its tests.
* **Guide (vignette and website "Get started" page):** the text is
  `vignettes/_children/_foodmatchr_body.Rmd`, included by
  `vignettes/foodmatchr.Rmd`. Its figures are drawn by
  `Rscript data-raw/vignette_figures.R`; do not edit the image files by hand.
* **Knowledge tables (lexicon):** CSV files in `inst/extdata/lexicon/` (facet
  terms, synonyms, stop words, qualifier words, descriptor map, implied
  facets, food groups, match codes). Propose new rows with the **"Lexicon
  entry"** issue template: the rows with their `source` and `scope`
  (`global`, or a three-letter ISO 3166-1 alpha-3 country code), example
  food names, and where the words come from and under which terms they may
  be shared. See "Contributing to the lexicon" in
  `vignette("lexicon", package = "foodmatchr")`.
* **Synthetic examples:** `inst/extdata/examples/`.
* **Website:** built by `pkgdown` from `_pkgdown.yml`; GitHub Actions publishes
  it on every push to `main`.

## Scope

The package matches two food lists that the user has prepared. Preparing the
lists (codes, names, "other, specify" foods, ids) is done in the user's own
scripts, outside the package. A pull request that adds a list-preparation
helper is out of scope.

## Code style

The package follows the rules of the rOpenSci pre-submission check
(`pkgcheck`), which runs the `lintr` rules of `goodpractice`. The `.lintr` file
in the repository holds exactly those rules, so

```r
lintr::lint_package()
```

reports what the check reports. Before a pull request it should report no
findings in the files you changed. The main rules:

* lines of at most **80 characters** (code, comments, roxygen text and
  examples);
* in tests, `expect_identical()` when the expected value is exact (use
  `expect_equal()` only for numbers compared with a tolerance), and the
  specific expectations (`expect_named()`, `expect_length()`, ...);
* `toString(x)` rather than `paste(x, collapse = ", ")`; `fixed = TRUE` for
  fixed patterns in `grepl()`, `sub()` and the like; no nested `ifelse()`;
* no `sapply()` (use `vapply()` with a declared type), no `<<-`, no
  `library()` or `require()` inside package code.

Use `# nolint` only where a rule cannot reasonably apply, name the rule, and
say why, e.g. `library(foodmatchr) # nolint: library_require_linter. vignette setup`.

The full `pkgcheck()` needs Universal Ctags and GNU Global, which have no
official Windows builds, so it runs on GitHub instead: the **pkgcheck**
workflow runs on every pull request (results in the Actions log), can be
started by hand (Actions -> pkgcheck -> Run workflow), and runs after
R-CMD-check on `main`, posting its results to the issue "pkgcheck results".

## Licence

By contributing, you agree that your contribution is released under the
package licence (MIT, see `LICENSE`).
