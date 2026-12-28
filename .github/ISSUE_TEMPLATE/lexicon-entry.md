---
name: Lexicon entry
about: Propose words for the shipped lexicon (synonym, form term, stop word, food group, ...)
title: "Lexicon: "
labels: lexicon
---

<!--
Thank you for helping to improve the lexicon. See "Contributing to the
lexicon" in vignette("lexicon", package = "foodmatchr").

Do not paste real project records: only food words and their source.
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

<!-- For each row, a food name it helps to read, and the identity / facets
that fm_facets() gives before and after. -->

| Food name | Before | After |
|---|---|---|
|  |  |  |

## Source and terms

<!-- Where the words come from (food composition table, dictionary, public
food list, ...), with year or version, and under which terms they may be
shared. For words known from a project's own food list: has the data owner
agreed to share them? -->

## Check

<!-- Matches the rows changed on lists with known decisions: correct matches
gained, and any correct match lost. -->

- [ ] I checked the rows in a project copy (see "Checking an addition" in the
      lexicon article).
- [ ] The issue holds no personal or confidential data.
