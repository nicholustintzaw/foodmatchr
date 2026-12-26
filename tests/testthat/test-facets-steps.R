# Unit tests for the internal steps of the facet parser (facets.R).

lex <- fm_lexicon()

test_that("descriptor values: facet, qualifier, ignored or negation", {
  dm <- data.frame(key = c("processed meat", "sweet", "none"),
                   facet = c("processing", "qualifier", "ignore"),
                   value = c("processed", "sweet", ""))
  expect_identical(.fm_descriptor_one("Processed meat", "processed meat", 1L,
                                      dm),
                   list(facet = "processing", value = "processed"))
  expect_identical(.fm_descriptor_one("Sweet", "sweet", 2L, dm),
                   list(qual = "sweet"))
  expect_identical(.fm_descriptor_one("None", "none", 3L, dm), list())
  expect_identical(.fm_descriptor_one("Not cooked", "not cooked", NA, dm),
                   list())
  expect_identical(.fm_descriptor_one("Big (large)", "big (large)", NA, dm),
                   list(qual = "Big  large "))
  expect_identical(.fm_join("", "a"), "a")
  expect_identical(.fm_join("a", "b"), "a, b")
})

test_that("descriptor columns: display text, qualifier text and facets", {
  d <- data.frame(t1 = c("Processed meat", "", "Another one"),
                  t2 = c("Big", "NULL", "Ground or powdered"))
  out <- .fm_descriptors(d, c("t1", "t2"), lex)
  expect_identical(out$text, c("Processed meat, Big", "",
                               "Another one, Ground or powdered"))
  expect_identical(out$qual[1:2], c("Big", ""))
  expect_identical(out$facets[[1]]$processing, "processed")
  expect_identical(out$facets[[3]]$physical, "powder")
  none <- .fm_descriptors(d, NULL, lex)
  expect_identical(none$text, rep("", 3))
  expect_identical(none$facets, rep(list(list()), 3))
})

test_that("implied facets: ground meat, stated values, preservation", {
  # group rules expanded to word rules, as fm_facets() does
  imp <- .fm_rule_words(lex$implied_facets, lex$food_groups)
  f <- .fm_ground_meat(list(physical = "powder"), imp, "beef", "beef")
  expect_identical(f$physical, "minced")
  f <- .fm_ground_meat(list(physical = "powder"), imp, "pepper", "pepper")
  expect_identical(f$physical, "powder")
  rows <- imp[imp$facet == "processing", ]
  expect_identical(.fm_implied_value("processing", rows, list(), "beef",
                                     "beef"),
                   c(value = "unprocessed",
                     label = "processing=unprocessed"))
  expect_identical(.fm_implied_value("processing", rows,
                                     list(preservation = "smoked"), "beef",
                                     "beef"),
                   c(value = "processed", label = "processing<-preservation"))
  expect_null(.fm_implied_value("processing", rows,
                                list(processing = "processed"), "beef",
                                "beef"))
  expect_null(.fm_implied_value("processing", rows, list(), "rice", "rice"))
  out <- .fm_implied(character(0), list(), lex)
  expect_identical(out$implied, character(0))
})

test_that("facet terms, stated facets and dairy 'whole'", {
  ft <- .fm_facet_terms(" chicken fried ", lex)
  expect_identical(ft$facets$cooking, "fried")
  expect_false(grepl("fried", ft$s, fixed = TRUE))
  f <- .fm_stated_facets(list(cooking = "raw"), list(fat = "low"))
  expect_identical(f, list(cooking = "raw", fat = "low",
                           preservation = "fresh"))
  expect_identical(.fm_stated_facets(list(cooking = "raw",
                                          preservation = "dried"), list()),
                   list(cooking = "raw", preservation = "dried"))
  f <- .fm_dairy_whole("milk", list(physical = "whole"))
  expect_identical(f, list(fat = "high"))
  f <- .fm_dairy_whole("milk", list(physical = c("whole", "sliced")))
  expect_identical(f$physical, "sliced")
  expect_identical(.fm_dairy_whole("rice", list(physical = "whole")),
                   list(physical = "whole"))
})

test_that("context synonyms and bracket qualifiers", {
  ctx <- lex$synonyms[lex$synonyms$context == "not_dairy", ]
  skip_if(!nrow(ctx), "no context synonyms in the lexicon")
  v <- ctx$variant[1]
  expect_identical(.fm_context_synonyms(v, lex), ctx$canonical[1])
  expect_identical(.fm_context_synonyms(c(v, "milk"), lex), c(v, "milk"))
  expect_identical(.fm_bracket_qualifiers("Salmon (fish)", c("salmon", "fish"),
                                          lex), "fish")
  expect_identical(.fm_bracket_qualifiers("Salmon", "salmon", lex),
                   character(0))
})
