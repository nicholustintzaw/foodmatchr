# foodmatchr

**Facet-based food-item matching between dietary data and reference databases, with managed manual review.**

> Status: early development (0.0.0.9003). All steps work in a first version: input check, facet parser, hierarchical matching and scoring, and review export/import with a decision log. They have been tested on one real food list (Vietnam, 943 items vs 5,905 reference items, about 35 seconds). Design notes: `vignette("design")`.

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
| processing | processed / unprocessed meat (sausage, ham; Intake tag "Processed meat"), refined, dehulled |
| maturity / fat / additive | ripe, unripe · lean, skimmed · with salt, sugar |

Reference **tag columns** (Intake `tag1` / `tag2`) are read into the same facets (`fm_facets(descriptors = )`), and **implied rules** fill facets that diet names rarely state (a meat word ⇒ unprocessed; a seed or grain word ⇒ whole). This keeps the two sides balanced.

## Workflow

```
0. Prepare input      English name + separate local name      fm_check_input()
1. Facets             same parser on diet AND reference        fm_facets()
2. Match (hierarchy)  (a) identity   -> fail = stop here       fm_match()
                      (b) cooking / preservation / physical / processing
                      (c) other facets
                      cut-offs at each level set by the user
3. Score and rank     identity, form, other scores, sorted     fm_score()
4. Review             export -> select, code, comment ->       fm_review_export()
                      import -> decision log (repeat rounds)   fm_review_import()
```

The package **does not try to make final decisions automatically**. Manual and expert review, often over several rounds, stays in the loop. foodmatchr makes that review faster (better candidates, explained scores, automatic form-gap flags) and reproducible (a decision log instead of a hand-edited master spreadsheet).

## Installation (development)

```r
# from a local clone
install.packages("path/to/foodmatchr", repos = NULL, type = "source")
# or, with devtools
# devtools::install_github("nicholustintzaw/foodmatchr")
```

## Example

```r
library(foodmatchr)

diet <- read.csv(system.file("extdata", "examples", "example_diet.csv", package = "foodmatchr"),
                 colClasses = "character")
fm_check_input(diet, code = "code", name_en = "name_en", name_local = "name_local")

ref <- read.csv(system.file("extdata", "examples", "example_reference.csv", package = "foodmatchr"),
                colClasses = "character")

fd <- fm_facets(diet, source = "diet")
fr <- fm_facets(ref, source = "reference")   # descriptors = c("tag1", "tag2") for Intake data

m <- fm_match(fd, fr, identity_min = 0.35, k = 10)   # cut-offs are your choice
head(m$candidates[, c("query_name", "ref_code", "ref_name", "rank", "total", "form_gap")])

fm_review_export(m, "review_round1.xlsx")
# ... reviewers fill in select_final, match_code, comment ...
res <- fm_review_import("review_round1.xlsx", log_file = "decision_log.csv")
fm_current_decisions("decision_log.csv")
```

All in one call (facets, match, result files, review workbook):

```r
m <- fm_run_match(diet, ref, "code", "name_en", "code", "name_en", out_dir = "out",
                  workbook = "review_round1.xlsx", identity_min = 0.35, k = 10)
```

## Workflow helpers

| R function | What it does | Stata twin (`Function_dofiles/foodmatchr_stata/`) |
|---|---|---|
| `fm_check_input()` | check a food list before matching | `fm_check_input_dta` |
| `fm_name_key()` | name key for comparing (any script, digits kept) | `fm_name_key` |
| `fm_namesim()` | edit-distance similarity and word share, row by row | `namesim` (`Function_dofiles/02_namesim.do`) |
| `fm_nearest()` | most similar name in another list | `fm_nearest` |
| `fm_flag_share()` | records and units with a flag, by group | `fm_flag_share` |
| `fm_format_num()`, `fm_write_csv()` | fixed-decimal text; CSV output | `string()`, `fm_export_csv` |
| `fm_qc_check()`, `fm_write_qc()` | QC workbook: summary sheet (with review level and action per check) + one sheet per check with all observed rows (and CSVs) | `fm_qc_init`, `fm_qc_add`, `fm_export_qc` |
| `fm_registry_ids()` | stable ids from a registry file (known keys keep their id, new keys get the next number) | `fm_registry_ids` |

The Stata twins give the same output as R, so a workflow step can be run in either.

## Knowledge tables

Domain knowledge lives in editable CSV files under `inst/extdata/lexicon/`: facet terms, synonyms, stop words, qualifier and dish words, the reference-tag map (`descriptor_map.csv`), implied-facet rules (`implied_facets.csv`), and match codes. Copy the folder, edit the files, and pass your copy with `fm_lexicon(dir = ...)`.

## Data policy

This repository contains code, lexicon tables and small **synthetic** examples only. Do not commit project food lists, reference databases or review workbooks. `.gitignore` excludes `*.xlsx` and `*.dta` by default.

## Development notes

* `NAMESPACE` is hand-written for now. After installing roxygen2, run `devtools::document()` to generate `man/` and the namespace from the roxygen comments.
* Tests: `devtools::test()` or `testthat::test_local()`.
