# Lexicon tables: provenance columns source and scope (#40); food groups (#43)

lex_tables <- c("facet_terms", "synonyms", "stopwords", "qualifier_words",
                "descriptor_map", "implied_facets", "food_groups")

test_that("every shipped table has source and scope", {
  lex <- fm_lexicon()
  for (nm in lex_tables) {
    expect_true(all(c("source", "scope") %in% names(lex[[nm]])), info = nm)
    expect_false(anyNA(lex[[nm]]$source), info = nm)
    expect_true(all(lex[[nm]]$scope == "global"), info = nm)
  }
  raw <- utils::read.csv(system.file("extdata", "lexicon", "match_codes.csv",
                                     package = "foodmatchr"))
  expect_true(all(c("source", "scope") %in% names(raw)))
})

test_that("fm_match_codes() returns code, label and definition only", {
  expect_named(fm_match_codes(), c("code", "label", "definition"))
})

test_that("a lexicon folder without source and scope is read as before", {
  src <- system.file("extdata", "lexicon", package = "foodmatchr")
  old <- file.path(tempfile(), "lexicon")
  dir.create(old, recursive = TRUE)
  for (f in c("facet_terms", "synonyms", "stopwords", "qualifier_words")) {
    x <- utils::read.csv(file.path(src, paste0(f, ".csv")),
                         stringsAsFactors = FALSE, na.strings = "")
    x$source <- NULL
    x$scope <- NULL
    utils::write.csv(x, file.path(old, paste0(f, ".csv")), row.names = FALSE,
                     na = "")
  }
  lex <- fm_lexicon(old)
  for (nm in lex_tables) {
    expect_true(all(c("source", "scope") %in% names(lex[[nm]])), info = nm)
    expect_true(all(lex[[nm]]$scope == "global"), info = nm)
  }
  expect_true(all(is.na(lex$synonyms$source)))
  # same parsing result as with the shipped lexicon (optional tables absent
  # in both comparisons)
  d <- data.frame(code = "1", name = "Brinjal, fried")
  expect_identical(fm_facets(d, "code", "name", lexicon = lex)$identity,
                   "eggplant")
})

test_that("an empty scope is read as global", {
  lex_dir <- file.path(tempfile(), "lexicon")
  dir.create(lex_dir, recursive = TRUE)
  file.copy(list.files(system.file("extdata", "lexicon",
                                   package = "foodmatchr"), full.names = TRUE),
            lex_dir)
  syn <- utils::read.csv(file.path(lex_dir, "synonyms.csv"),
                         stringsAsFactors = FALSE, na.strings = "")
  syn$scope[1] <- NA
  utils::write.csv(syn, file.path(lex_dir, "synonyms.csv"), row.names = FALSE,
                   na = "")
  expect_identical(fm_lexicon(lex_dir)$synonyms$scope[1], "global")
})

# ---- food groups (#43) -------------------------------------------------------

test_that("the shipped food-group table has one group per word", {
  fg <- fm_lexicon()$food_groups
  expect_true(all(c("word", "group", "source", "scope") %in% names(fg)))
  expect_false(anyDuplicated(fg$word) > 0)
  expect_true(all(c("meat", "cereal", "pulse", "fish", "fruit", "vegetable",
                    "dairy") %in% fg$group))
  expect_true(any(grepl("FAOSTAT", fg$source, fixed = TRUE)))
  # every word that had its own meat / grain / pulse rule before has a group
  expect_true(all(c("beef", "chicken", "offal", "rice", "grain", "lentil",
                    "chickpea") %in% fg$word))
})

test_that("group rules become word rules for every word of the group", {
  imp <- data.frame(word = c(NA, "egg"), group = c("meat", NA),
                    facet = "processing", value = c("unprocessed", NA),
                    role = c("trigger", "except"))
  fg <- data.frame(word = c("beef", "goat", "rice"),
                   group = c("meat", "meat", "cereal"))
  out <- .fm_rule_words(imp, fg)
  expect_identical(sort(out$word[out$role == "trigger"]), c("beef", "goat"))
  expect_identical(out$word[out$role == "except"], "egg")
  # no group rows, no group column or no group table: rules as given
  expect_identical(.fm_rule_words(imp[2, ], fg), imp[2, ])
  expect_identical(.fm_rule_words(imp[, -2], fg), imp[, -2])
  expect_identical(nrow(.fm_rule_words(imp, fg[0, ])), 1L)
})

test_that("a word of a ruled group gets the implied facet", {
  f <- fm_facets(c("Quinoa", "Camel meat, boiled", "Cowpeas", "Rye bread"))
  expect_identical(f$physical[1], "whole")
  expect_identical(f$processing[2], "unprocessed")
  expect_identical(f$physical[3], "whole")
  expect_identical(f$implied[1], "physical=whole")
})

test_that("fm_facets() and fm_match() show the food group", {
  f <- fm_facets(c("Chicken rice", "Mango, ripe", "Stone soup"))
  expect_identical(f$food_group, c("meat; cereal", "fruit", NA))
  m <- fm_match(fm_facets("Beef, boiled"), fm_facets("Beef, raw"),
                identity_min = 0.5)
  expect_identical(m$candidates$q_food_group, "meat")
  expect_identical(m$candidates$r_food_group, "meat")
})

test_that("a lexicon folder without food groups is read as before", {
  src <- system.file("extdata", "lexicon", package = "foodmatchr")
  old <- file.path(tempfile(), "lexicon")
  dir.create(old, recursive = TRUE)
  file.copy(list.files(src, full.names = TRUE), old)
  file.remove(file.path(old, "food_groups.csv"))
  imp <- utils::read.csv(file.path(old, "implied_facets.csv"),
                         stringsAsFactors = FALSE, na.strings = "")
  imp <- imp[is.na(imp$group), setdiff(names(imp), "group")]
  imp <- rbind(imp, data.frame(word = "beef", facet = "processing",
                               value = "unprocessed", role = "trigger",
                               source = NA, scope = "global"))
  utils::write.csv(imp, file.path(old, "implied_facets.csv"),
                   row.names = FALSE, na = "")
  lex <- fm_lexicon(old)
  expect_identical(nrow(lex$food_groups), 0L)
  expect_true("group" %in% names(lex$implied_facets))
  f <- fm_facets(c("Beef, boiled", "Quinoa"), lexicon = lex)
  expect_identical(f$processing, c("unprocessed", NA))
  expect_identical(f$food_group, c(NA_character_, NA_character_))
  expect_output(print(lex), "food groups : 0 words in 0 groups")
})
