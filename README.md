# foodmatchr

<!-- badges: start -->
[![Project Status: Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/nicholustintzaw/foodmatchr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/nicholustintzaw/foodmatchr/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/nicholustintzaw/foodmatchr/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/nicholustintzaw/foodmatchr/actions/workflows/pkgdown.yaml)
[![pkgcheck](https://github.com/nicholustintzaw/foodmatchr/actions/workflows/pkgcheck.yaml/badge.svg)](https://github.com/nicholustintzaw/foodmatchr/actions/workflows/pkgcheck.yaml)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

**Facet-based food-item matching between dietary data and reference databases, with managed manual review.**

> Status: in development (0.0.0.9021), usable. All steps work: input check, facet parser, hierarchical matching and scoring, review export, QC after every round, consolidation into a decision log, and a lexicon that can learn from reviewed decisions between rounds and countries. The steps have been tested on real food lists (for example Vietnam, 943 items vs 5,905 reference items, about 35 seconds). Website: <https://nicholustintzaw.github.io/foodmatchr/>. Start with the guide `vignette("foodmatchr")` (concept and workflow, on synthetic data); the December 2026 design record is `vignette("design")`.

## Why

Matching foods recorded in dietary surveys to a reference database (an environmental-impact or food-composition table) is usually done with fuzzy string matching followed by long manual review. String similarity is a poor guide here:

* Diet names are faceted, for example *"Beef meat, lean, ca. 5% fat, boiled\* (without salt), drained"*.
* Reference names are short commodity names, for example *"Beef meat"*.
* Most of the string is cooking, salt and fat information that the reference never states.

foodmatchr first breaks every name, on **both** sides, into the same facets, and then matches in a fixed hierarchy.

| Facet | Examples |
|---|---|
| identity (main food) | beef, salmon, teff, amaranth |
| part | leaf, root, yolk, wing |
| cooking | raw, boiled, steamed, fried, roasted, grilled, poached |
| preservation | fresh, dried, salted, fermented, smoked, canned |
| physical form | flour, powder, paste, split, whole, juice, minced |
| processing | processed / unprocessed meat (sausage, ham; a reference tag such as "Processed meat"), refined, dehulled |
| maturity / fat / additive | ripe, unripe · lean, skimmed · with salt, sugar |

Reference **tag columns** (for example `tag1` / `tag2`) are read into the same facets (`fm_facets(descriptors = )`), and **implied rules** fill facets that diet names rarely state (a meat word ⇒ unprocessed; a seed or grain word ⇒ whole). This keeps the two sides balanced.

## Workflow

```
0. Prepare input      English name + separate local name      fm_check_input()
1. Matching unit      what one query row is; the scope         (your script)
2. Facets             same parser on diet AND reference        fm_facets()
                      knowledge in lexicon tables              fm_lexicon()
3. Match (hierarchy)  (a) identity   -> fail = stop here       fm_match()
                      (b) cooking / preservation / physical / processing
                      (c) other facets
                      cut-offs at each level set by the user
                      identity, form, other scores, ranked     fm_rerank()
4. Review             export -> select, code, comment          fm_review_export()
5. Review QC          check each reviewed workbook, fix        fm_review_qc()
                      open queries -> next round               fm_review_import()
6. Consolidate        all rounds -> decision log, final list   fm_review_consolidate()
Between rounds        harvest, test and add lexicon entries    fm_lexicon_harvest()
                                                               fm_lexicon_evaluate()
```

The package **does not try to make final decisions automatically**. Manual and expert review, often over several rounds, stays in the loop. foodmatchr makes that review faster (better candidates, explained scores, automatic form-gap flags) and reproducible (a decision log instead of a hand-edited master spreadsheet).

## Installation (development)

```r
# install.packages("remotes")
remotes::install_github("nicholustintzaw/foodmatchr", build_vignettes = TRUE)
# or from a local clone
install.packages("path/to/foodmatchr", repos = NULL, type = "source")
```

## Example

```r
library(foodmatchr)

diet <- read.csv(system.file("extdata", "examples", "example_diet.csv", package = "foodmatchr"),
                 colClasses = "character")
fm_check_input(diet, code = "code", name = "name_en", name_local = "name_local")

ref <- read.csv(system.file("extdata", "examples", "example_reference.csv", package = "foodmatchr"),
                colClasses = "character")

fd <- fm_facets(diet, code = "code", name = "name_en", source = "diet")
fr <- fm_facets(ref, code = "code", name = "name_en", source = "reference")   # descriptors = c("tag1", "tag2") for tag columns

m <- fm_match(fd, fr, identity_min = 0.35, k = 10)   # cut-offs are your choice
head(m$candidates[, c("query_name", "ref_code", "ref_name", "rank", "total", "form_gap")])

fm_review_export(m, "review_round1.xlsx")
# ... reviewers fill in select_final, match_code, comment; expert columns; final_note ...
qc <- fm_review_qc("review_round1.xlsx")             # after every round
fm_write_qc(qc$checks, "review_qc_round1.xlsx")      # fix the workbook until no stop-level rows
fin <- fm_review_consolidate("review_round1.xlsx", log_file = "decision_log.csv")   # when nothing is open
fin$decisions
```

All in one call (facets, match, result files, review workbook):

```r
m <- fm_run_match(diet, ref, "code", "name_en", "code", "name_en", out_dir = "out",
                  workbook = "review_round1.xlsx", identity_min = 0.35, k = 10)
```

## Input checks

| R function | What it does |
|---|---|
| `fm_check_input()` | check a food list before matching |
| `fm_qc_check()`, `fm_write_qc()` | QC workbook: summary sheet (with review level and action per check) + one sheet per check with all observed rows (and CSVs) |

Preparing the two lists (codes, names, foods without a code) is done in your
own scripts; the package starts from the prepared lists.

## Knowledge tables

Domain knowledge lives in editable CSV files under `inst/extdata/lexicon/`: facet terms, synonyms, stop words, qualifier and dish words, the reference-tag map (`descriptor_map.csv`), implied-facet rules (`implied_facets.csv`), food groups (`food_groups.csv`), and match codes. Make a project copy with `fm_lexicon_copy()`, add checked entries with `fm_lexicon_add()` (the old table is kept in `backup/`), bring the copy up to date after a package update with `fm_lexicon_update()`, and pass it with `fm_lexicon(dir = ...)`. Rows hold everywhere (`scope` "global") or in one country (a three-letter code such as "VNM"); country rows are used only when named, as in `fm_lexicon(scope = "VNM")`. When you match several countries or rounds, `fm_lexicon_harvest()` suggests entries from reviewed decisions, `fm_lexicon_evaluate()` tests them on another reviewed list, and `fm_lexicon_contribution()` writes the text of a "Lexicon entry" issue to share them with the package; see `vignette("rounds")` and `vignette("lexicon")`.

The shipped lexicon is updated only with package releases: usually at least six months apart, earlier only when a meaningful set of entries is ready. Each release lists its **Lexicon changes** in the NEWS. To hear about them, watch the repository's releases on GitHub ("Watch" -> "Custom" -> "Releases").

## Related tools

* [stringdist](https://CRAN.R-project.org/package=stringdist) computes string distances between names; foodmatchr uses it inside the identity comparison, but adds the food knowledge (facets, synonyms, food groups) that plain string distance lacks.
* [fuzzyjoin](https://CRAN.R-project.org/package=fuzzyjoin) joins two tables on approximate string matches. It returns matches by distance; foodmatchr instead ranks candidates by facets in a fixed hierarchy and records the manual review of each choice.

## Citation

Run `citation("foodmatchr")` for the reference to cite.

## Data policy

This repository contains code, lexicon tables and small **synthetic** examples only. Do not commit project food lists, reference databases or review workbooks. `.gitignore` excludes `*.xlsx` and `*.dta` by default.

## Contributing

Questions, problem reports and suggestions are welcome as
[issues](https://github.com/nicholustintzaw/foodmatchr/issues). See the
[contributing guide](.github/CONTRIBUTING.md) for how changes are made (one issue,
one branch, tests and `R CMD check` before merging) and never attach real project
data. This project is released with a
[Contributor Code of Conduct](.github/CODE_OF_CONDUCT.md); by taking part you agree
to abide by its terms.

## Development notes

* `man/` and `NAMESPACE` are generated from the roxygen comments in `R/`: run `roxygen2::roxygenise()` after changing them.
* Vignette: the text of the guide is `vignettes/_children/_foodmatchr_body.Rmd` (included by `vignettes/foodmatchr.Rmd`); its figures are drawn by `Rscript data-raw/vignette_figures.R`.
* Website: `pkgdown::build_site()` locally; on GitHub, `.github/workflows/pkgdown.yaml` builds and publishes it to GitHub Pages on every push to `main`.
* Tests: `devtools::test()` or `testthat::test_local()`.
* Metadata: `codemeta.json` is made from `DESCRIPTION` with `codemetar::write_codemeta()`; run it again when `DESCRIPTION` changes. The citation is in `inst/CITATION`.
