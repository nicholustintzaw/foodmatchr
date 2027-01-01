---
name: Lexicon entry
about: Propose words for the shipped lexicon (synonym, form term, stop word, food group, ...)
title: "Lexicon: "
labels: lexicon
---

<!--
Thank you for helping to improve the lexicon.

Easiest: make the text of this issue with

  fm_lexicon_contribution(my_lex, evaluation = ev, file = "contribution.md")

and paste the file here in place of this template. See
vignette("rounds", package = "foodmatchr"), "Sharing your entries with the
package".

Do not paste real project records: only food words and their source. Food
names from your own lists only if you may share them.
-->

## Rows

<!-- The rows as they appear in the CSV file, with the header line. One block
per table. Scope is "global" or one three-letter country code (ISO 3166-1
alpha-3, for example VNM, ETH, IND). -->

Table: `synonyms.csv`

```
variant,canonical,context,source,scope

```

## Example food names

<!-- Optional. For each row, a food name it helps to read and what changed
(GAINED / LOST / NEW WRONG CANDIDATE in fm_lexicon_evaluate()). Only names
you may share. -->

| Row | Food name | Result |
|---|---|---|
|  |  |  |

## Source and terms

<!-- Where the words come from (food composition table, dictionary, public
food list, ...), with year or version, and under which terms they may be
shared. For words known from a project's own food list: has the data owner
agreed to share them? -->

## Check

<!-- fm_lexicon_evaluate() of the shipped lexicon (current) against your
copy (new) on a list with reviewed matches: correct matches gained, lost and
new wrong candidates, and the verdict. -->

- [ ] I checked the rows in a project copy.
- [ ] The issue holds no personal or confidential data.
