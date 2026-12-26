# Lexicon tables: provenance columns source and scope (#40)

lex_tables <- c("facet_terms", "synonyms", "stopwords", "qualifier_words",
                "descriptor_map", "implied_facets")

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
