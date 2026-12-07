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
