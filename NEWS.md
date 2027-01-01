# foodmatchr 0.0.0.9021

## 2026-12-31: documentation and metadata for the rOpenSci submission (#56)

* The Get started guide describes the lexicon helpers: a project copy is made with `fm_lexicon_copy()` and extended with `fm_lexicon_add()` (no longer by copying the folder by hand), `fm_lexicon_update()` brings in package updates, and harvest, evaluate and contribution are introduced with a link to `vignette("rounds")`. The workflow table, the steps for a new pair of lists and the function reference include them. The limit on repeated query names now reflects `group_repeats`.

* The package help page (`?foodmatchr`) shows the full workflow, including review QC, consolidation and the lexicon functions, and links the articles. The design record lists the lexicon functions in its interface table and notes that `fm_benchmark()` was considered but not built.

* One step numbering everywhere (0 prepare, 1 matching unit and scope, 2 facets and lexicon, 3 match, 4 review workbook, 5 review QC, 6 consolidate), as in the guide and the website menu. One wording for lexicon releases (usually at least six months apart, earlier only for a meaningful set of entries).

* README: current status, general wording for reference tag columns, a section on related tools (stringdist, fuzzyjoin), a citation section; project status badge "Active".

* New `inst/CITATION` (`citation("foodmatchr")`) and `codemeta.json`.

* `fm_lexicon_contribution()` returns its text as an object of class `fm_lexicon_contribution`, printed by a print method, instead of printing inside the function. Assigning the result no longer prints it.

* The version is raised to 0.0.0.9021.

# foodmatchr 0.0.0.9020

## 2026-12-31: sharing lexicon entries with the package (#52)

* New function `fm_lexicon_contribution()`: writes the text of a "Lexicon entry" issue from a project copy of the lexicon: the rows the shipped lexicon does not have (by table, with `source` and `scope`; a row that changes a shipped row is marked), and, when an `fm_lexicon_evaluate()` result is given, its counts and verdict. Food names from the user's lists are added only with `examples = TRUE`; codes and the name of the copy folder are never included. The text is printed, returned invisibly and optionally written to a file; nothing is sent.

* New article "Improving matching round by round" (`vignette("rounds")`): two rounds for one country and a second country on synthetic lists (harvest, test, add to the project copy, match again), then "Sharing your entries with the package" and "Getting lexicon updates".

* The "Lexicon entry" issue template matches the text of `fm_lexicon_contribution()`. CONTRIBUTING has a new section "Reviewing lexicon entries (maintainers)": checks, scope, testing, adding with `fm_lexicon_add()`, recording under "Lexicon changes" in NEWS with credit, and releases at least six months apart. The README says how to hear about lexicon updates; the lexicon article's "Contributing" section is shorter and points to the new article.

* From this version, each release lists its changes to the shipped lexicon under **Lexicon changes**. No lexicon table changed in this version.

* `backup/` folders made by `fm_lexicon_add()` inside `inst/extdata/lexicon` are ignored by git and by the package build.

* Existing functions and results are unchanged.

* The version is raised to 0.0.0.9020.

# foodmatchr 0.0.0.9019

## 2026-12-31: helpers for project copies of the lexicon (#51)

* New function `fm_lexicon_copy()`: copies the shipped lexicon tables into a project folder and writes `lexicon_info.txt` with the package version and date of the copy. The file is not a CSV file, so the lexicon fingerprint is unchanged. A folder that already holds lexicon tables is not overwritten.

* New function `fm_lexicon_add()`: adds rows to a lexicon folder after checking each one: a `source` is given, the `scope` is "global" or a three-letter code, the required columns are filled in, a synonym is one word for one word, the row is not already in the folder, it does not conflict with an existing row that applies together with it (same scope, or either row global; rows of two different countries do not conflict; an existing row is never changed), and it is not repeated. Rows that fail are skipped and listed with the reason; the others are added. The old table is saved to `<dir>/backup/<table>_<date-time>.csv` first. It takes rows in a table's own columns (`table = "synonyms"`, ...) or reviewed `fm_lexicon_harvest()` output (rows with `keep = "yes"` for synonyms and stopwords). Words are written in lower case. The folder of an installed package is refused.

* New function `fm_lexicon_update()`: lists the rows of the shipped lexicon that a project copy does not have and the rows where they differ, and says which version the copy was made from. With `apply = TRUE` the new rows are added (with a backup). Rows of the copy are never changed or removed.

* The article "Developing the lexicon" uses the new functions for making a copy and adding entries, and has a new section "Keeping a project copy up to date". The README is updated.

* Existing functions and results are unchanged.

* The version is raised to 0.0.0.9019.

# foodmatchr 0.0.0.9018

## 2026-12-30: harvest lexicon entries from decisions and test them (#42)

* New function `fm_lexicon_harvest()`: reads reviewed decisions (a decision log or current decisions) and lists suggested lexicon entries: `synonym` rows (a decided pair whose names differ by one word, such as "bhindi" -> okra), `multi_word` rows (names that differ by more than one word, decided by hand) and `unknown_word` rows (words of decided names that no reference name has). Each row has the number of items, match codes, example names and a note; rows marked CAUTION (the word is itself a food of the reference list) or CONFLICT (one word, two meanings) need a close look. Nothing is written to a lexicon; empty `keep`, `source` and `scope` columns are for the reviewer. With `file`, the rows are written to a workbook with an instructions sheet.

* New function `fm_lexicon_evaluate()`: matches a list whose answers are known (reviewed decisions) with a current and a new lexicon and gives each item a status: GAINED, LOST, NEW WRONG CANDIDATE, correct in both or wrong in both. The verdict is REVIEW FIRST when any item is lost or has a new wrong candidate, ADOPT when items are gained and none lost, and NO CHANGE otherwise. With `file`, the report is written to a workbook with the statuses coloured.

* The article "Developing the lexicon" has a new section "Harvesting entries from decisions and testing them", with two synthetic countries: entries harvested from one country and tested on the other, where one entry ("saag" -> spinach) holds in the first but not in the second.

* Existing functions and results are unchanged.

* The version is raised to 0.0.0.9018.

# foodmatchr 0.0.0.9017

## 2026-12-27: parser fixes for plurals and two-word foods (#48)

* Plural rule: names ending in "-ves" now keep the "e" ("Olives" -> olive, "Cloves" -> clove, "Chives" -> chive), with a short list for "-f" (leaf, loaf, half, calf, shelf, knife); "-ches", "-shes", "-xes" and "-sses" lose "es" ("Peaches" -> peach, "Vetches" -> vetch, "Radishes" -> radish, "Fishes" -> fish, "Mosses" -> moss). "Geese" -> goose; "molasses" and "species" stay as they are; quiche, brioche and ceviche keep their "e". Before, these were read as "olif", "peache", "geese", "molasse" and similar, and could not match their singular forms.

* Two neighbouring words that together are a word of the `food_groups` table are joined before synonyms are applied: "Cow peas" -> cowpea (a pulse; before it was read as "beef pea", a processed meat when dried), "Chick peas" -> chickpea, "Egg plant" -> eggplant (before grouped as egg), "Grape fruit" -> grapefruit, "Hemp seeds" -> hempseed. The two words still trigger implied facets, so "Hemp seeds" keeps `physical = whole`.

* `food_groups.csv` is rebuilt with `data-raw/food_groups.R`: the workarounds for the old parser are removed; olive, clove, peach, vetch, molasses and goose now come from the FAO names directly. "cottonseed" is now in the group oilseed (FAO "Cotton seed"), following the script's rule for words in two groups.

* On the example data, facets, candidates, scores and review sheets are identical to version 0.0.0.9016 apart from the lexicon fingerprint. On larger lists a few names change, all of the kinds above.

* The version is raised to 0.0.0.9017.

# foodmatchr 0.0.0.9016

## 2026-12-27: lexicon scope and lexicon record (#41)

* `fm_lexicon()` has a new argument `scope`. Lexicon rows hold everywhere (`scope` "global") or in one country, written as a three-letter ISO 3166-1 alpha-3 code ("VNM", "ETH"). By default only the global rows are used; country rows are used only when their country is named, for example `fm_lexicon(dir, scope = "VNM")`. Several codes can be given, for example `scope = c("LAO", "THA")` to borrow Thai rows as a proxy for a list from Laos. A message says how many country rows were left out, names countries asked for that have no rows, and names scope values that are not three-letter codes. Country codes in the files are read in upper case. All shipped rows are global, so results with the shipped lexicon do not change.

* New function `fm_lexicon_scopes()`: lists the scopes of a lexicon folder (global and each country code), the rows and tables of each, and whether they are used always, only when named, or never (a value that is not a three-letter code). Its help page explains the scopes, lists example country codes and links to the full UN M49 and ISO code lists.

* Every lexicon carries a record "name | scope | fingerprint", for example "shipped 0.0.0.9016 | scope: global | 1a2b3c4d" or "project copy: my_lexicon | scope: global, VNM | ...": the package version or the folder name (never the full path), the scope used, and a checksum of the CSV contents. It is the attribute `lexicon_id` of `fm_lexicon()` and `fm_facets()` output, and `fm_lexicon()` prints it with the number of rows per scope.

* `fm_match()` records the lexicon in `settings$lexicon`, so the review workbook shows it in its `settings` sheet, and `print()` shows it. `fm_match()` warns when the query facets, the reference facets and its `lexicon` argument come from different lexicons (the same name can then be read differently on each side) and records all three. `fm_run_match()` always uses one lexicon.

* `fm_review_import()` adds the column `lexicon` to the decision log (after `reference_version`), read from the workbook's `settings` sheet; it is empty for workbooks exported by an older version.

* The article "Developing the lexicon" has new sections on scope and the lexicon record, on what the shipped lexicon covers (global rows only so far, not complete, especially for local food names of Asia and Africa), and on contributing entries. A new "Lexicon entry" issue template collects proposed rows with their source, scope and terms of use. The guide, the README and the contributing guide are updated.

* On the example data, facets, candidates, scores and review sheets are identical to version 0.0.0.9015, apart from the new `lexicon` setting and log column.

* The version is raised to 0.0.0.9016.

# foodmatchr 0.0.0.9015

## 2026-12-26: food groups in the lexicon (#43)

* New lexicon table `food_groups.csv`: food word -> food group (cereal, pulse, meat, fish, fruit, vegetable, dairy, egg, nut, oilseed, root_tuber, spice, stimulant, sugar, oil_fat, beverage); 198 words. Most words are derived from the FAOSTAT item lists (Production: Crops and livestock products; Food Balances), licence CC BY 4.0, cited in `source`; see `inst/COPYRIGHTS`. The derivation script is `data-raw/food_groups.R`; the FAO files themselves are not part of the package.

* `implied_facets.csv` rules can name a food `group` instead of a word. The 42 single meat, grain and pulse words are replaced by three group rules (`meat` -> `processing = unprocessed`; `cereal` and `pulse` -> `physical = whole`); the seed and spice words keep their own rules. Every replaced word is in `food_groups.csv` with its group, so items read as before. Foods new to the groups now get the same implied facet, for example "Quinoa", "Rye", "Fonio", "Cowpeas" (`physical = whole`) and "Camel" (`processing = unprocessed`).

* `fm_facets()` has a new column `food_group`, and `fm_match()` candidate tables have `q_food_group` and `r_food_group`. They help reviewers and are not used in scores; the review workbook is unchanged.

* Lexicon folders without `food_groups.csv`, or with `implied_facets.csv` without a `group` column, are read as before.

* On the example data all facets, candidates, scores and review workbooks are identical to version 0.0.0.9014, apart from the new columns.

* The article "Developing the lexicon" has a new section on food groups; the guide and the `fm_lexicon()` and `fm_facets()` help pages describe them.

* The version is raised to 0.0.0.9015.

# foodmatchr 0.0.0.9014

## 2026-12-26: article "Developing the lexicon" (#45)

* New article `vignette("lexicon")`: what the lexicon does, its tables and their `source` and `scope` columns, how to make a project copy and add an entry, how to check that an addition helps and harms no other match, and what belongs in the shipped lexicon versus a project copy. It uses small synthetic lists only.

* The lexicon section of the guide is now a short summary that points to the article. The `fm_lexicon()` help page links to it.

* No change to functions or results.

* The version is raised to 0.0.0.9014.

# foodmatchr 0.0.0.9013

## 2026-12-26: lexicon tables record source and scope (#40)

* Every lexicon table (`synonyms`, `facet_terms`, `implied_facets`, `descriptor_map`, `qualifier_words`, `stopwords`, `match_codes`) has two new columns: `source` (where the entry comes from) and `scope` (`global`, or a region or country code). All shipped entries are `source = "foodmatchr authors, project experience (reviewed)"`, `scope = "global"`; no entry was changed, so matching results are the same. The scope is recorded only for now; applying it in matching follows in #41.

* `fm_lexicon()` returns both columns for every table. Lexicon folders made with an earlier version are read as before: `source` empty, `scope` `"global"` (an empty scope also means `"global"`).

* `fm_match_codes()` still returns `code`, `label` and `definition` only.

* The `fm_lexicon()` help page and the guide explain the two columns and what belongs in the shipped lexicon (general vocabulary with a source whose terms allow it) and what belongs in a project copy (names from your own food lists).

* The version is raised to 0.0.0.9013.

# foodmatchr 0.0.0.9012

## 2026-12-26: the decision log keeps the earlier decision (#38)

* For workbooks exported with `prior_decisions`, the decision log of `fm_review_import()` and the decisions of `fm_review_consolidate()` have a column `prior_decision` after `source_row` (after `copied_from` with name groups): all earlier decisions of the item, joined by "; ", empty for items without one. A different item or match code (as listed by the QC check `review_prior_differs`) stays visible after consolidation. `source_row` is unchanged. Workbooks without the `prior_decision` column give the same log as before.

* The version is raised to 0.0.0.9012.

# foodmatchr 0.0.0.9011

## 2026-12-26: QC of decisions that differ from an earlier decision (#35)

* `fm_review_qc()` has a new check `review_prior_differs` (level review) for workbooks exported with `prior_decisions`. It lists, one row per query item, the items whose decision differs from the earlier decision for the same name: another reference item (compared by final reference code, so a `manual_ref_code` equal to the earlier code is the same item; unmatched counts as one item) or the same item with another match code. When a name has several earlier decisions, a selected row that agrees with one of them is not listed. The table shows the current and the earlier decision(s). The check does not block consolidation: the reviewer's `match_code` stays the final decision. Workbooks without the `prior_decision` column are checked as before.

* The version is raised to 0.0.0.9011.

# foodmatchr 0.0.0.9010

## 2026-12-26: earlier decisions as suggestions (#14, part b)

* `fm_review_export(prior_decisions = , prior_source = )` shows the final decisions of earlier work (for example the `decisions` table of `fm_review_consolidate()`, or its CSV) as suggestions. Earlier decisions are matched on the query name after cleaning and shown in a new column `prior_decision` (after the candidate flag), for example "code 2 Matched with form gap (GDQS review 2025)", plus the earlier final note. The candidate row of the earlier reference item is labelled; an earlier "unmatched" labels the manual row; an earlier reference item that is not a candidate gets an extra row (`row_type = "prior_suggestion"`, rank 98, `review_id` `<code>|prior1`). Several earlier decisions for one name are all shown. Nothing is selected for the reviewer. The default (`NULL`) writes the same review sheet as before.

* Earlier decisions are linked by reference code, so they are meant for work that uses the same reference list (for example the same composition or emission database), not for country-specific lists. With `ref_list`, earlier codes that are not in it are left out, with a message.

* The reviewer's `match_code` is the final decision. In the decision log, `source_row` says whether the earlier decision was taken: `"candidate = prior"`, `"manual_entry = prior"` (earlier and current decision both unmatched) or `"prior_suggestion"`.

* The version is raised to 0.0.0.9010.

# foodmatchr 0.0.0.9009

## 2026-12-26: one decision for items with the same name (#14, part a)

* `fm_review_export(group_repeats = TRUE)` marks query items whose names are the same after cleaning (`fm_clean()`: case, punctuation, spacing), for example several codes that carry one name. Two columns are added to the review sheet: `name_group` (grey, after the candidate flag), the code of the group's lead item (the lowest code), and `apply_to_repeats` (orange, after `match_code`). The items of a group follow their lead. The default (`FALSE`) writes the same review sheet as before.

* The reviewer decides the lead item and puts 1 in `apply_to_repeats` on its selected row(s). `fm_review_import()` and `fm_review_consolidate()` then give the same decision to the items of the group without a selection of their own: in the decision log they have `source_row = "copied"` and a new column `copied_from` (the lead's code; only in logs of such workbooks, and older logs still combine with them). An item decided on its own rows keeps its own decision. The reviewer's `match_code` stays the final say.

* `fm_review_qc()` has three checks for such workbooks: `review_repeat_apply_misplaced` (stop: `apply_to_repeats` not 0 or 1, or on a row that is not a selected row of a lead), `review_repeat_own_decision` (review: own decisions in a group, next to the lead's) and `review_repeat_copied` (info: items that get the lead's decision; they no longer count as `review_no_decision`).

* The version is raised to 0.0.0.9009, so a workbook with the new columns opened with an older foodmatchr gives the "update foodmatchr" message.

# foodmatchr 0.0.0.9008

## 2026-12-25: matching only, no list-preparation helpers (#32)

* **Breaking:** the list-preparation helpers are removed: `fm_name_key()`, `fm_namesim()`, `fm_nearest()`, `fm_flag_share()`, `fm_format_num()`, `fm_registry_ids()` and `fm_write_csv()`. Preparing the two lists (codes, names, ids for foods without a code) is done in each project's own scripts, before the package is called. Scripts that used these functions need their own copy of them. The package keeps the input checks (`fm_check_input()`, `fm_qc_check()`, `fm_write_qc()`) and everything from facets to consolidation.

* The CSV files written by `fm_write_qc(csv_dir =)` and the decision log of `fm_review_consolidate(log_file =)` are now written with `utils::write.csv()` directly (UTF-8, no row names, missing values as empty cells). The only difference: a large whole number may now be written in scientific notation (`1e+05` instead of `100000`); text columns are unchanged.

* All mentions of Stata twins are removed from the help pages, the guide, the README, the website and the contributing guide. The section "R and Stata" of the guide is now "Where the code lives", and Figures 1 and 5 are redrawn. This replaces #13 (R and Stata parity), which is closed, and settles which helpers stay exported.

* Build leftovers committed by mistake (`vignettes/foodmatchr.R`, `vignettes/design.R`, `vignettes/design.html`, `vignettes/.build.timestamp`) are removed and ignored.

## 2026-12-25: the package covers matching only (#12 closed)

* The guide, the design notes, the figures and the website description now describe matching only: preparing the two lists, facets, candidates, review, QC and consolidation. The former step 7 (using the matched codes after consolidation) and the wording about ingredient shares are removed; what is done with the final decisions belongs to each project's own scripts.

* Two QC action texts are reworded to match: `review_whole_and_parts` now says "Decide whether the item is answered as a whole or by its parts", and `review_multi_selected` "keep one item, or keep several". No function or argument changes.

## 2026-12-25: smaller functions (#11)

* `fm_review_export()` is split into short internal steps (new file `R/review_export.R`): build the rows, add information, arrange the columns, then write each sheet. The metadata sheet writer is split the same way. No function is longer than 50 lines or has a cyclomatic complexity above 15. Results and the exported workbook are unchanged (checked cell by cell and on the workbook XML).

* `fm_review_qc()` is split the same way (new file `R/review_qc_checks.R`): prepare the sheet, flag the rows, build the tables, then the 16 checks in four groups. The QC results are unchanged.

* `fm_review_import()` and `fm_review_consolidate()` are split the same way (new file `R/review_import.R`): check the selected rows of each item, build the decision-log rows, then, for consolidation, run the QC, import the rounds in order, compute the group status and sort the decisions. Results, error messages and the decision log are unchanged.

* `fm_match()` is split into its stages (new file `R/match_steps.R`): the identity index (words, rarity weights, inverted index), stage (a) per query item with the string fallback, stages (b) and (c) (facet states, scores and filters), then the output tables. Candidates, scores and ranks are unchanged.

* `fm_check_input()`, `fm_run_match()`, `fm_write_qc()` and `fm_registry_ids()` are split into short internal steps as well (helpers next to each function, in the same file). Results, printed reports, files and workbooks are unchanged. One edge case is fixed on the way: `fm_run_match()` no longer loses a column name when a candidate table has a single column besides the codes and names (never the case with `fm_match()` output).

* The facet parser internals are split the same way: descriptor values, implied facets (ground meat, one facet at a time), facet terms, stated facets, dairy "whole", context synonyms and bracket qualifiers each have their own helper. `fm_facets()` output is unchanged; checked on the example data, on 300 synthetic rows with every descriptor-map entry, and on the 2318 food names of three country workflows.

* New unit tests for the helpers of every split function and for the print methods of `fm_facets`, `fm_lexicon` and `fm_review_import` objects. Test coverage rises from 94% to 98%.

## 2026-12-25: one definition of the review workbook (#10)

* The columns of the review sheet are defined in one internal table (`R/review_schema.R`), read by `fm_review_export()`, the metadata sheet, `fm_review_import()` and `fm_review_qc()`. Adding a reviewer column is now one change in one place. The exported workbook is unchanged.

* `fm_review_import()` and `fm_review_qc()` require the same columns and check them in the same way. A sheet without them stops with "Not a foodmatchr review sheet; missing: ..."; before, `fm_review_import()` gave the unclear "replacement has 0 rows, data has 1".

* Older workbooks are still read: reviewer columns that are not in the review sheet (for example `final_note`, `final_reviewer` and `final_date` in workbooks written before 0.0.0.9006) are treated as empty, with a message that names them. Columns removed on purpose at export (`drop`) are not reported. A workbook written by a newer foodmatchr gives a message to update the package.

* Review dates stay optional: QC and consolidation never require `review_date` or `final_date` or check their form, and keep them as text. The metadata sheet now says so ("Optional: date of the decision, in any form") instead of asking for `YYYY-MM-DD`; this is the only change to the exported workbook.

## 2026-12-25: public interface (#9)

* **Breaking:** `fm_score()` is renamed `fm_rerank()`, because genieclust exports a function called `fm_score()` (#7). Arguments and results are unchanged. The old name is removed rather than kept as a deprecated alias, since the package has not been released yet; replace `fm_score(` with `fm_rerank(` in your scripts.

* **Breaking:** the reference list is called `ref` everywhere. `fm_match(query, reference, ...)` becomes `fm_match(query, ref, ...)`, `fm_compare_facets(query, reference)` becomes `fm_compare_facets(query, ref)`, and the `list_labels` of `fm_review_export()` (also used by `fm_run_match()`) are named `query` and `ref` instead of `query` and `reference`. Results are unchanged. Calls that pass the lists by position need no change; calls that use `reference =` must change it to `ref =`.

* **Breaking:** functions that take one list name its columns `code` and `name`. `fm_check_input(data, code, name_en, name_local)` becomes `fm_check_input(data, code, name, name_local)`. `fm_facets()` no longer has the defaults `code = "code"` and `name = "name_en"`: for a data frame, give both column names (it stops with a clear message otherwise); a character vector of names still needs neither. Functions that take two lists keep `query_code`, `query_name`, `ref_code` and `ref_name`. Results are unchanged.

* **Breaking:** `allow_multi` now follows the review stage. `fm_review_import()` defaults to `allow_multi = TRUE`: while the review is in progress, several selected rows per query are imported. `fm_review_consolidate()` defaults to `allow_multi = FALSE`: at the final stage, several selected rows are accepted only when the reviewer gave them all match code 5 (multiple match); otherwise consolidation stops with the import errors. The two defaults were the other way round before, so a finished review with several code-1 rows per query that consolidated silently now stops; give those rows code 5, keep one row, or set `allow_multi = TRUE` after a team decision. The `review_multi_selected` QC action now says this.

* The results of `fm_check_input()`, `fm_review_qc()`, `fm_review_import()` and `fm_review_consolidate()` now have a class (`fm_input_check`, `fm_review_qc`, `fm_review_import`, `fm_review_consolidate`) and a `print()` method with a short summary: counts, the checks or items that need attention, and what to do next. As for `fm_match()` (class `fm_candidates`), the contents are unchanged: the same data frame or list, with the same `$` elements; use `unclass()` or `str()` to see the full object.

* The agreed public interface (naming rules and every exported function by step) is a new last section of `vignette("design")`. The reference index on the website has one group per step: step 4 (review workbook), step 5 (review QC) and step 6 (consolidation) are now separate groups.

## 2026-12-22: rOpenSci pre-submission check

* New GitHub Actions workflow `pkgcheck.yaml` that runs rOpenSci's pre-submission check (`pkgcheck()`) on pull requests, by hand, and after R-CMD-check on `main`, posting the results to one issue ("pkgcheck results"); a pkgcheck badge in the README, and a note in the contributing guide on why the full check runs on GitHub rather than on Windows (#24).

* Code style (#8): a `.lintr` file with the lint rules of the rOpenSci pre-submission check (`goodpractice` 1.2.0), and a "Code style" section in the contributing guide. The package code, tests, the figure script in `data-raw/` and the vignettes now follow these rules (no lint findings), with output unchanged; the vignettes no longer trip goodpractice's chunk parser (CSS as a `<style>` block, the text diagram fenced with `~~~`). Help pages regenerated with roxygen2 8.1.1 (`DESCRIPTION` now records `Config/roxygen2/version`).

* Maintainer details completed in `DESCRIPTION` (real email in place of the placeholder, ORCID added), and the copyright holder in `LICENSE` and `LICENSE.md` corrected to "foodmatchr authors" (#6).

* The examples of `fm_review_qc()` and `fm_review_consolidate()` now run (no more `\dontrun{}`): QC of a first-round workbook with a code-3 decision missing its reason and final note, and consolidation of a finished review; synthetic lists, `tempdir()` only, openxlsx needed (#5).

* Runnable examples for `fm_score()` (re-ranking with other weights), `fm_write_csv()`, `fm_run_match()`, `fm_review_export()`, `fm_review_import()` and `fm_current_decisions()`, on the synthetic example lists and writing only to `tempdir()`; the review examples need openxlsx and fill two decisions in code, as a reviewer would in Excel (#2).

* New contributing guide (`.github/CONTRIBUTING.md`: reporting problems without project data, one issue and one branch per change, checks before merging, where things live, Stata twins) and code of conduct (`.github/CODE_OF_CONDUCT.md`, Contributor Covenant 2.1), both linked from the README (#1).

* `fm_check_input()` and the metadata sheet writer of `fm_review_export()` no longer use the global assignment operator `<<-`: the helpers now return their result instead of changing a variable outside themselves. Output unchanged (#3).

# foodmatchr 0.0.0.9007

## 2026-12-19: CSV numbers as Stata writes them

* `fm_write_csv()` never writes numbers in scientific notation: a code such as 100000 is written `100000`, not `1e+05`, so R and Stata CSV outputs stay identical (found in the SHiFT Diet → FE workflow: `fmdcode` 100000). Other numbers are written as before.
* Test in `tests/testthat/test-tools.R`.

# foodmatchr 0.0.0.9006

## 2026-12-14: final note after the expert review

* Review sheet, reviewer columns now in three parts: first review (`select_final`, `match_code`, `manual_ref_code`, `manual_ref_name`, `form_gap_note`, `assumption_note`, `comment`, `reviewer`, `review_date`), expert (`expert_question`, `expert_response`), and the new **final note** (`final_note`, `final_reviewer`, `final_date`): the consolidated note on the review and the expert answer, carried into the decision log and the final list. Explained in the metadata and instructions sheets.
* Codes 3 (assumption) and 4 (proxy) now need a reason (`comment` or `assumption_note`) **and** a `final_note`: `fm_review_qc()` (check `review_rationale_missing`, column `missing` says which; `final_note_cols = NULL` turns the final-note part off) and `fm_review_import()`.
* `fm_review_qc()`: new checks `review_expert_no_final_note` (review: an expert was asked but no final note) and `review_extra_columns` (info: columns added by hand, which are not consolidated). The exported columns are recorded in the `settings` sheet (`review_columns`).

## 2026-12-14: review workbook explains itself

* `fm_review_export()`:
  * new first sheet **`metadata`**: what the workbook is for, what the query and reference lists are, what each sheet holds and the meaning of every column of the review and reference-list sheets (group, who fills it in), for reviewers who have not used the package;
  * sheets now in reading order: `metadata`, `instructions`, `review`, `match_codes`, the reference list, `settings`;
  * general names only: the reference-list sheet is called `reference_list` by default (was `ref_list`), and the instructions say "query item" instead of "diet item";
  * new `list_labels = c(query = ..., reference = ...)`: what the two lists are, in plain words (metadata and instructions);
  * new `column_notes`: meanings of the extra columns added with `query_info`, `ref_info` or `ref_list`;
  * the `settings` sheet records the list labels, the reference-list sheet, the candidate flag and the package version.
* `fm_review_qc()` and `fm_review_consolidate()` find the reference-list sheet from the `settings` sheet when `ref_list_sheet` is not given.
* `fm_run_match()` passes `labels` as list labels (e.g. "query list (diet)") unless `review_args` has `list_labels`.
* Vignette and tests updated.

# foodmatchr 0.0.0.9005

## 2026-12-11: review QC (after every round) and consolidation of all rounds

The review now has three steps: step 4 export (`fm_review_export()`), step 5 QC of each reviewed workbook (`fm_review_qc()`, after every round) and step 6 consolidation (`fm_review_consolidate()`, once nothing is open). Linking values is now step 7.

* New `fm_review_qc()`: checks a reviewed workbook before the decisions are consolidated and returns `fm_qc_check()` objects for `fm_write_qc()`. Stop-level checks: invalid `select_final`, missing or invalid `match_code`, queries with no decision (with `groups`, a group is answered by its whole-item row or by all its parts), selected manual rows without or with an unknown `manual_ref_code`, codes 3 / 4 without a rationale. Review / info: whole item and parts both answered, codes or manual codes on unselected rows, candidates selected as unmatched, code 9 without a rationale (optional), queries with more than one selected row (for a team decision) and all selected rows with their final reference code.
* `fm_review_import()` gains `allow_multi`: several selected rows per item are imported (e.g. several reference items kept after a team decision). Unmatched decisions (code 9) now get an empty `ref_code` and `ref_name`, also when a candidate row was selected.
* New `fm_review_consolidate()`: imports the reviewed workbooks of all rounds, in order, into one decision log and returns the final decisions (one row per query x chosen reference item, with `group`, `level` and `n_ref_items`). It checks each workbook with `fm_review_qc()` first and stops on stop-level rows (open queries of an earlier round are allowed) or when a group is still unanswered after the last round.
* Vignette: section "Steps 4-6: review, QC and consolidation" with a worked two-round example; figures 1, 4 and 5 redrawn (`data-raw/vignette_figures.R`).
* Tests in `tests/testthat/test-review-qc.R`.

# foodmatchr 0.0.0.9004

## 2026-12-10: documentation and website

* New vignette `vignette("foodmatchr")`: the concept and workflow guide (synthetic data only), also the "Get started" page of the website. Its text is `vignettes/_children/_foodmatchr_body.Rmd`; figures are drawn by `data-raw/vignette_figures.R`.
* `man/` and `NAMESPACE` are now generated by roxygen2 (the exports are unchanged).
* pkgdown website (`_pkgdown.yml`), published to GitHub Pages by `.github/workflows/pkgdown.yaml`; `R CMD check` on GitHub Actions (`.github/workflows/R-CMD-check.yaml`).
* `vignette("design")` is kept as the December 2026 design record.

## 2026-12-09: review workbook easier to use

* `fm_review_export()`:
  * `has_candidate` column ("yes" / "no", name set by `candidate_flag`) with the key columns, replacing the 0/1 `no_identity_candidate`, so items with no proposed candidate (manual row only) are easy to filter.
  * `ref_list` (+ `ref_list_sheet`): an extra sheet with the reference list to search for a manual or proxy match; `manual_ref_code` gets a drop-down of its first column.
  * `drop`: regular expressions of evidence or info columns to leave out of the review sheet. `query_code` and `rank` may be dropped too (both are in `review_id`); `review_id`, `round`, `row_type`, `query_name`, `ref_code`, `ref_name`, the candidate flag, `select_final`, `match_code` and `manual_ref_code` are always kept.
  * `col_order`: columns to put first, in that order (the others follow).
  * Instructions sheet: `manual_ref_code` is the reference code (the old text named the Intake fmdcode).
* `fm_review_import()` reads `query_code` from `review_id` when the column is not in the sheet.
* `fm_run_match()` gains `review_args`, a list passed on to `fm_review_export()` (e.g. `ref_list`, `drop`, `candidate_flag`, `col_order`).
* Tests in `tests/testthat/test-review.R`.

# foodmatchr 0.0.0.9003

## 2026-12-09: review level and action for each QC check

* `fm_qc_check()` gains `level` (`"review"` (default), `"stop"` = must have 0 rows, `"info"`) and `action` (one line: what the reviewer looks for or does). The `summary` sheet of `fm_write_qc()` is now `check`, `level`, `n_rows`, `action`, `description`, `type`, `sheet`, so a review can start from the summary sheet (Stata: `fm_qc_add ..., level() action()`).
* Tests updated in `tests/testthat/test-qc.R`.

# foodmatchr 0.0.0.9002

## 2026-12-09: QC workbooks and stable ids

Taken from the food environment (FE) vs diet workflow. Stata twins in `Dofiles/Function_dofiles/foodmatchr_stata/` (loaded by `_load_all.do`) give the same output.

* `fm_qc_check()`, `fm_write_qc()`: a quality check is a name, a one-sentence description and **all its observed rows** (not only a count). `fm_write_qc()` writes one workbook: a `summary` sheet (check, type, description, number of rows, sheet) and one sheet per check, plus each check as `<check>.csv` (Stata: `fm_qc_init`, `fm_qc_add`, `fm_export_qc`, in `fm_export_qc.do`).
* `fm_registry_ids()`: reproducible pseudo codes such as `VN_OTH001`. Ids are kept in a registry CSV: a key seen before keeps its id in every run, a new key gets the next number, and ids are never renumbered or reused (Stata: `fm_registry_ids`).
* Stata `fm_flag_share` and `fm_check_input_dta` also save a `.dta` when `saving()` ends in `.dta`.
* Tests in `tests/testthat/test-qc.R`.

# foodmatchr 0.0.0.9001

## 2026-12-08: workflow helpers moved into the package

New functions, taken from the food environment (FE) vs diet workflow so that the project scripts hold no helper code. Each has a Stata twin with the same rules and output in `Dofiles/Function_dofiles/foodmatchr_stata/` (load with `_load_all.do`).

* `fm_name_key()`: name key for comparing names. Keeps letters of any script and digits, unlike `fm_clean()` (Stata: `fm_name_key`, the `clean` option of `namesim`).
* `fm_namesim()`: similarity (edit distance) and word share of two name vectors, row by row (Stata: `namesim`, `Function_dofiles/02_namesim.do`).
* `fm_nearest()`: the most similar name in another list, for example a questionnaire item for each "other, specify" food (Stata: `fm_nearest`).
* `fm_flag_share()`: records and units with a flag, by group (Stata: `fm_flag_share`).
* `fm_format_num()`, `fm_write_csv()`: number to text with fixed decimals; CSV writing (UTF-8, empty cells for missing values) (Stata: `string(x, "%12.<d>f")`, `fm_export_csv`).
* `fm_run_match()`: facets for both lists, `fm_match()`, the standard result files (candidates with trace columns) and the round-1 review workbook, in one call.
* Tests in `tests/testthat/test-tools.R`.

# foodmatchr 0.0.0.9000

## 2026-12-07: stop word

* `unspecified` added to `stopwords.csv`: Intake names such as "Fish (unspecified type)" now score as the plain food. Vietnam diet check: rank 1 59.6% → 59.5% (one item), top 3/5/10 unchanged. Found while matching the Vietnam food environment detailed audit.

## 2026-12-06 (third update): reference tags and the processing facet

* New facet **`processing`** (processed / unprocessed meat; refined, dehulled, wholegrain cereal). It is compared at stage (b) with cooking, preservation and physical form.
* New lexicon table **`descriptor_map.csv`**: full tag values (Intake `tag1` / `tag2`) → facet + value, `qualifier` text, or `ignore`. "Not processed meat (fresh meat)" and "Processed meat" were previously dropped or unused. They now set `processing`, and "Ground or powdered" / "Whole" set `physical`.
* New lexicon table **`implied_facets.csv`**: rules that fill an unstated facet from identity words on both lists. A meat word gives `processing = unprocessed`, or `processed` with cured / smoked / salted / dried / canned / fermented / pickled. A seed, grain or pulse word gives `physical = whole`. `except` words block a rule. A stated value always wins.
* `fm_facets()` output gains `processing` and `implied`; `descriptor` now shows all raw tag values.
* `fm_match()`: when both values are only implied, the facet counts as `both_not_stated` (no evidence). Candidates gain `q_implied`, `r_implied`, `r_descriptor`, and the review workbook shows them. Facet objects without the new columns are still accepted.
* Parser: "ground" with a meat word = minced (not powder); new terms: sausage, ham, bacon, salami, corned, luncheon, pate, minced (kept in identity), medium fat, lean and fat. New stop words: grade, average, industrial, medium.
* Vietnam example: rank-1 share of the final fmdcode went from 55% to 60% overall, and from 33% to 61% for meat items with a processing tag. The top-10 share was unchanged at about 88%. These are in-sample figures.

## 2026-12-06 (second update)

* `fm_match()` implemented: hierarchical identity -> form -> other matching with user cut-offs (`identity_min` required). Candidates carry the reference code (`ref_code`, e.g. Intake `fmdcode`). Items failing stage (a) are returned in `no_identity_match`. Optional string-similarity fallback for typos.
* `fm_score()` implemented: component scores plus banded / weighted / lexicographic sorting.
* `fm_review_export()` / `fm_review_import()` / `fm_current_decisions()` implemented: Excel review workbook with drop-downs; validated import; append-only decision log; next round leaves out decided items.
* `fm_facets(descriptors = )`: parse extra descriptor columns (Intake `tag1` / `tag2`) with the name.
* Parser rules: raw implies fresh; "whole" in dairy means full fat; compound words glue in either word order on both sides.
* First real-data example: Vietnam food list vs Intake/GDQS (project folder, not in this repo).

* Package skeleton: DESCRIPTION, RStudio project, README, design vignette.
* `fm_check_input()`: step-0 checks (English name / local name split, codes as text, code-name consistency).
* `fm_facets()`, `fm_clean()`: balanced facet decomposition for diet and reference names.
* `fm_compare_facets()`: five-state facet comparison (match, conflict, ref/query not stated, both not stated).
* `fm_lexicon()`, `fm_match_codes()`: editable CSV knowledge tables.
* `fm_match()`, `fm_score()`, `fm_review_export()`, `fm_review_import()`: documented stubs; design under discussion.
