# synthetic lists: country A gives the entries, country B tests them
h_ref <- data.frame(
  code = paste0("R", 1:8),
  name = c("Okra, boiled", "Okra, fried", "Fenugreek leaves, raw",
           "Spinach, boiled", "Saag, boiled", "Rice, white, boiled",
           "Taro leaves, boiled", "Colocasia, boiled"),
  stringsAsFactors = FALSE)
h_dec_a <- data.frame(
  query_code = paste0("A", 1:6),
  query_name = c("Bhindi, boiled", "Bhindi, fried", "Methi leaves, raw",
                 "Saag, cooked", "Chawal, boiled", "Kachu, boiled"),
  ref_code = c("R1", "R2", "R3", "R4", "R6", NA),
  ref_name = c("Okra, boiled", "Okra, fried", "Fenugreek leaves, raw",
               "Spinach, boiled", "Rice, white, boiled", NA),
  match_code = c(1, 1, 1, 2, 1, 9),
  stringsAsFactors = FALSE)
h_query_b <- data.frame(
  code = paste0("B", 1:4),
  name = c("Bhindi, fried", "Saag, boiled", "Rice, white, boiled",
           "Kachu, boiled"),
  stringsAsFactors = FALSE)
h_dec_b <- data.frame(
  query_code = h_query_b$code, query_name = h_query_b$name,
  ref_code = c("R2", "R5", "R6", "R8"),
  ref_name = h_ref$name[c(2, 5, 6, 8)],
  match_code = 1, stringsAsFactors = FALSE)

# a project copy of the shipped lexicon with extra synonym rows
h_copy <- function(rows, name) {
  d <- file.path(tempdir(), name)
  unlink(d, recursive = TRUE)
  dir.create(d)
  file.copy(list.files(system.file("extdata", "lexicon",
                                   package = "foodmatchr"),
                       full.names = TRUE), d)
  cat(paste0(rows, ",,test,global\n"), file = file.path(d, "synonyms.csv"),
      append = TRUE, sep = "")
  fm_lexicon(d)
}

h_eval <- function(rows, name, ...) {
  fm_lexicon_evaluate(h_query_b, h_ref, "code", "name", "code", "name",
                      decisions = h_dec_b, current = fm_lexicon(),
                      new = h_copy(rows, name), identity_min = 0.3, ...)
}

test_that("harvest lists synonyms, multi-word rows and unknown words", {
  h <- fm_lexicon_harvest(h_dec_a, fm_facets(h_ref, "code", "name"))
  expect_named(h, c("type", "word", "canonical", "table", "n_items",
                    "match_codes", "examples", "note", "keep", "source",
                    "scope"))
  syn <- h[h$type == "synonym", ]
  expect_identical(syn$word, c("bhindi", "methi", "saag"))
  expect_identical(syn$canonical, c("okra", "fenugreek", "spinach"))
  expect_identical(syn$n_items, c(2L, 1L, 1L))
  expect_true(all(syn$table == "synonyms"))
  expect_match(syn$note[syn$word == "saag"], "CAUTION", fixed = TRUE)
  expect_identical(h$word[h$type == "multi_word"], "chawal")
  unk <- h[h$type == "unknown_word", ]
  expect_identical(unk$word, "kachu")
  expect_match(unk$note, "left unmatched", fixed = TRUE)
  expect_true(all(h$keep == "" & h$source == "" & h$scope == ""))
  expect_identical(attr(h, "lexicon_id"), attr(fm_lexicon(), "lexicon_id"))
})

test_that("harvest flags a word proposed with two meanings", {
  d <- h_dec_a
  d$query_name[2] <- "Bhindi, fried"
  d$ref_code[2] <- "R4"
  d$ref_name[2] <- "Spinach, boiled"
  d$query_name[2] <- "Bhindi, boiled"
  h <- fm_lexicon_harvest(d, fm_facets(h_ref, "code", "name"))
  expect_match(h$note[h$word == "bhindi"], "CONFLICT", fixed = TRUE)
})

test_that("harvest reads a decision log and keeps the latest decision", {
  log <- h_dec_a
  log$round <- "1"
  log$imported_at <- "2026-01-01 10:00:00"
  old <- log[1, ]
  old$ref_code <- "R4"
  old$ref_name <- "Spinach, boiled"
  old$imported_at <- "2025-12-01 10:00:00"
  f <- tempfile(fileext = ".csv")
  utils::write.csv(rbind(old, log), f, row.names = FALSE, na = "")
  h <- fm_lexicon_harvest(f, fm_facets(h_ref, "code", "name"))
  expect_false("spinach" %in% h$canonical[h$word == "bhindi"])
  expect_identical(h$n_items[h$word == "bhindi"], 2L)
})

test_that("harvest checks its inputs", {
  rf <- fm_facets(h_ref, "code", "name")
  expect_error(fm_lexicon_harvest(h_dec_a[, -5], rf), "missing: match_code",
               fixed = TRUE)
  expect_error(fm_lexicon_harvest(h_dec_a, h_ref))
  other <- h_copy("bhindi,okra", "harvest_other")
  expect_warning(fm_lexicon_harvest(h_dec_a, rf, lexicon = other),
                 "another lexicon", fixed = TRUE)
  none <- fm_lexicon_harvest(h_dec_a[1:2, ][0, ], rf)
  expect_identical(nrow(none), 0L)
})

test_that("harvest writes a workbook", {
  skip_if_not_installed("openxlsx")
  rf <- fm_facets(h_ref, "code", "name")
  f <- tempfile(fileext = ".xlsx")
  h <- fm_lexicon_harvest(h_dec_a, rf, file = f)
  expect_identical(openxlsx::getSheetNames(f), c("instructions", "harvest"))
  expect_identical(nrow(openxlsx::read.xlsx(f, "harvest")), nrow(h))
  expect_error(fm_lexicon_harvest(h_dec_a, rf, file = f), "overwrite",
               fixed = TRUE)
})

test_that("evaluate finds gains and gives ADOPT", {
  ev <- h_eval(c("bhindi,okra", "chawal,rice"), "eval_adopt")
  expect_s3_class(ev, "fm_lexicon_evaluation")
  expect_identical(ev$items$status[ev$items$query_code == "B1"], "GAINED")
  expect_match(ev$verdict, "^ADOPT")
  expect_identical(ev$summary$current[1], 4L)
  expect_output(print(ev), "GAINED", fixed = TRUE)
})

test_that("evaluate reports lost items and new wrong candidates", {
  ev <- h_eval(c("bhindi,okra", "saag,spinach", "kachu,taro"), "eval_lost")
  st <- stats::setNames(ev$items$status, ev$items$query_code)
  expect_identical(st[["B2"]], "LOST")
  expect_identical(st[["B4"]], "NEW WRONG CANDIDATE")
  expect_identical(ev$items$status[1:2], c("LOST", "NEW WRONG CANDIDATE"))
  expect_match(ev$verdict, "^REVIEW FIRST")
})

test_that("evaluate gives NO CHANGE and checks its inputs", {
  ev <- h_eval("xyzzy,okra", "eval_none")
  expect_match(ev$verdict, "^NO CHANGE")
  expect_error(fm_lexicon_evaluate(h_query_b, h_ref, "code", "name", "code",
                                   "name", h_dec_b, fm_lexicon(),
                                   fm_lexicon()),
               "identity_min", fixed = TRUE)
  expect_message(
    fm_lexicon_evaluate(h_query_b[1:3, ], h_ref, "code", "name", "code",
                        "name", h_dec_b, fm_lexicon(), fm_lexicon(),
                        identity_min = 0.3),
    "not in `query`", fixed = TRUE)
  d <- h_dec_b
  d$match_code <- 9
  expect_error(fm_lexicon_evaluate(h_query_b, h_ref, "code", "name", "code",
                                   "name", d, fm_lexicon(), fm_lexicon(),
                                   identity_min = 0.3),
               "No item", fixed = TRUE)
})

test_that("evaluate writes a coloured report", {
  skip_if_not_installed("openxlsx")
  f <- tempfile(fileext = ".xlsx")
  ev <- h_eval("bhindi,okra", "eval_file", file = f)
  expect_identical(openxlsx::getSheetNames(f), c("summary", "items"))
  expect_identical(nrow(openxlsx::read.xlsx(f, "items")), nrow(ev$items))
})
