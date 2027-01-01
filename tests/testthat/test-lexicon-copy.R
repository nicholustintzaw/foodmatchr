fresh_copy <- function(name) {
  d <- file.path(tempdir(), name)
  unlink(d, recursive = TRUE)
  suppressMessages(fm_lexicon_copy(d))
  d
}
read_tab <- function(d, t) {
  utils::read.csv(file.path(d, paste0(t, ".csv")), colClasses = "character",
                  na.strings = character(0))
}
fp <- function(x) sub(".*\\| ", "", attr(x, "lexicon_id"))

test_that("fm_lexicon_copy copies the tables and records the version", {
  d <- file.path(tempdir(), "copy_basic")
  unlink(d, recursive = TRUE)
  expect_message(fm_lexicon_copy(d), "Copied", fixed = TRUE)
  shipped <- list.files(system.file("extdata", "lexicon",
                                    package = "foodmatchr"),
                        pattern = "\\.csv$")
  expect_setequal(list.files(d, pattern = "\\.csv$"), shipped)
  info <- read.dcf(file.path(d, "lexicon_info.txt"))
  expect_identical(unname(info[1, "Copied_from"]),
                   paste("foodmatchr", utils::packageVersion("foodmatchr")))
  # the info file does not change the fingerprint
  expect_identical(fp(fm_lexicon(d)), fp(fm_lexicon()))
  expect_error(fm_lexicon_copy(d), "already holds", fixed = TRUE)
})

test_that("fm_lexicon_add adds checked rows and backs up the table", {
  d <- fresh_copy("copy_add")
  n0 <- nrow(read_tab(d, "synonyms"))
  rows <- data.frame(
    variant = c("Bhindi", "brinjal", "lauki ki", "methi", "kerela", "tinda",
                "methi"),
    canonical = c("okra", "tomato", "gourd", "fenugreek", "bitter", "gourd",
                  "fenugreek"),
    source = c("list", "list", "list", "", "list", "list", "list"),
    scope = c("IND", "global", "IND", "IND", "India", "", "IND"))
  expect_message(rep <- fm_lexicon_add(d, rows, table = "synonyms"), # nolint
                 "3 row(s) added, 4 skipped", fixed = TRUE)
  expect_s3_class(rep, "fm_lexicon_report")
  expect_identical(rep$reason, c(
    "", "conflicts with the global row 'brinjal -> eggplant'",
    "a synonym is one word for one word", "no source",
    "scope is not 'global' or a three-letter country code", "", ""))
  syn <- read_tab(d, "synonyms")
  expect_identical(syn$scope[syn$variant == "bhindi"], "IND")
  expect_identical(syn$scope[syn$variant == "tinda"], "global")
  expect_identical(nrow(syn), n0 + 3L)
  expect_length(list.files(file.path(d, "backup")), 1)
  expect_true("bhindi" %in% fm_lexicon(d, scope = "IND")$synonyms$variant)

  again <- suppressMessages(fm_lexicon_add(d, rows[c(1, 1), ], "synonyms"))
  expect_identical(again$reason,
                   rep("already in the lexicon", 2))
  expect_output(print(again), "already in the lexicon", fixed = TRUE)
})

test_that("fm_lexicon_add checks columns, tables and the installed folder", {
  d <- fresh_copy("copy_checks")
  expect_error(fm_lexicon_add(d, data.frame(variant = "a", source = "s"),
                              "synonyms"),
               "canonical", fixed = TRUE)
  expect_error(fm_lexicon_add(d, data.frame(x = 1), "nonsense"))
  expect_error(fm_lexicon_add(d, data.frame(x = 1)), "neither", fixed = TRUE)
  # a folder inside an installed foodmatchr is refused
  lib <- file.path(tempdir(), "fake_lib")
  inst <- file.path(lib, "foodmatchr", "extdata", "lexicon")
  dir.create(inst, recursive = TRUE, showWarnings = FALSE)
  old <- .libPaths()
  on.exit(.libPaths(old))
  .libPaths(c(lib, old))
  expect_error(fm_lexicon_add(inst, data.frame(word = "a", source = "s"),
                              "stopwords"),
               "installed package", fixed = TRUE)
})

test_that("fm_lexicon_add takes reviewed fm_lexicon_harvest() rows", {
  d <- fresh_copy("copy_harvest")
  h <- data.frame(
    type = c("synonym", "unknown_word", "unknown_word", "multi_word",
             "synonym"),
    word = c("bhindi", "ki", "kachu", "chawal", "saag"),
    canonical = c("okra", "", "", "rice", "spinach"),
    table = c("synonyms", "stopwords", "facet_terms", "synonyms",
              "synonyms"),
    keep = c("yes", "Yes", "yes", "yes", "no"),
    source = "Country A decisions", scope = "IND")
  rep <- suppressMessages(fm_lexicon_add(d, h))
  expect_identical(rep$status, c("added", "added", "added", "skipped"))
  expect_identical(rep$table, c("synonyms", "synonyms", "stopwords",
                                "facet_terms"))
  expect_true(all(c("bhindi", "chawal") %in% read_tab(d, "synonyms")$variant))
  expect_true("ki" %in% read_tab(d, "stopwords")$word)
  expect_false("saag" %in% read_tab(d, "synonyms")$variant)
  none <- suppressMessages(fm_lexicon_add(d, h[h$keep == "no", ]))
  expect_identical(nrow(none), 0L)
})

test_that("fm_lexicon_update lists and adds new shipped rows", {
  d <- fresh_copy("copy_update")
  expect_message(same <- fm_lexicon_update(d), # nolint
                 "0 row(s) of the package not in the copy", fixed = TRUE)
  expect_identical(nrow(same), 0L)

  # as if the copy were older, with one own row and one changed row
  syn <- read_tab(d, "synonyms")
  first <- syn$variant[1]
  syn <- syn[-1, ]
  syn$canonical[1] <- "something"
  syn <- rbind(syn, data.frame(variant = "bhindi", canonical = "okra",
                               context = "", source = "own", scope = "IND"))
  utils::write.csv(syn, file.path(d, "synonyms.csv"), row.names = FALSE)
  unlink(file.path(d, "food_groups.csv"))

  rep <- suppressMessages(fm_lexicon_update(d))
  expect_identical(sum(rep$status == "new in package"),
                   1L + nrow(read_tab(system.file("extdata", "lexicon",
                                                  package = "foodmatchr"),
                                      "food_groups")))
  expect_identical(rep$status[rep$table == "synonyms"],
                   c("new in package", "differs from package"))
  expect_message(fm_lexicon_update(d), "1 row(s) only in the copy",
                 fixed = TRUE)
  expect_false(file.exists(file.path(d, "food_groups.csv")))

  done <- suppressMessages(fm_lexicon_update(d, apply = TRUE))
  expect_true(all(done$status %in% c("added", "differs from package")))
  syn2 <- read_tab(d, "synonyms")
  expect_true(all(c(first, "bhindi") %in% syn2$variant))
  expect_identical(syn2$canonical[1], "something")
  expect_true(file.exists(file.path(d, "food_groups.csv")))
  expect_true("Updated_from" %in% colnames(read.dcf(file.path(d,
                                                       "lexicon_info.txt"))))
  expect_output(print(done), "differs from package", fixed = TRUE)
  expect_error(fm_lexicon_update(file.path(tempdir(), "no_such_lexicon")),
               "no lexicon tables", fixed = TRUE)
})

test_that("fm_lexicon_add compares country rows with global rows", {
  d <- fresh_copy("copy_scope")
  rows <- data.frame(variant = c("brinjal", "brinjal", "bhindi"),
                     canonical = c("tomato", "eggplant", "okra"),
                     source = "list", scope = "IND")
  rep <- suppressMessages(fm_lexicon_add(d, rows, "synonyms"))
  expect_identical(rep$reason, c(
    "conflicts with the global row 'brinjal -> eggplant'",
    "already in the lexicon as a global row", ""))
  # the same entry made global later (for example by a maintainer)
  up <- suppressMessages(fm_lexicon_add(d, data.frame(
    variant = c("bhindi", "bhindi"), canonical = c("okra", "ladyfinger"),
    source = "list", scope = c("global", "THA")), "synonyms"))
  expect_identical(up$status, c("added", "added"))
  bad <- suppressMessages(fm_lexicon_add(d, data.frame(
    variant = "bhindi", canonical = "gumbo", source = "list",
    scope = "global"), "synonyms"))
  expect_match(bad$reason, "^conflicts with the (global|IND|THA) row")
})
