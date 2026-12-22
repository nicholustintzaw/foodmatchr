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
  terms, synonyms, stop words, descriptor map, implied facets, match codes).
  Explain each new row in the issue or pull request: where the term comes from
  and which food culture or data set it serves.
* **Synthetic examples:** `inst/extdata/examples/`.
* **Website:** built by `pkgdown` from `_pkgdown.yml`; GitHub Actions publishes
  it on every push to `main`.

## Stata twins

Several workflow helpers have a Stata twin with the same rules and output (for
example `fm_write_csv()` and `fm_export_csv`, `fm_registry_ids()` and
`fm_registry_ids`). The Stata files are kept with the projects that use them,
not in this repository. A change to such a helper must keep the R and Stata
output identical (same files, same cells, same number formatting); say in the
pull request whether the Stata twin needs the same change.

## Code style

Follow the style of the surrounding code. The agreed style and its `lintr`
settings are being set up in issue #8; this section will point to them once
that issue is closed.

## Licence

By contributing, you agree that your contribution is released under the
package licence (MIT, see `LICENSE`).
