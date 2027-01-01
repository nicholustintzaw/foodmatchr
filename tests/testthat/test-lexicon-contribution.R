contrib_copy <- function(name = "contrib") {
  d <- file.path(tempdir(), name)
  unlink(d, recursive = TRUE)
  suppressMessages(fm_lexicon_copy(d))
  d
}

contrib_add <- function(d) {
  suppressMessages({
    fm_lexicon_add(d, data.frame(
      variant = c("bhindi", "saag"), canonical = c("okra", "spinach"),
      source = "Example dictionary, 2026", scope = "global"),
      table = "synonyms")
    fm_lexicon_add(d, data.frame(word = "tinned", source = "Example list",
                                 scope = "IND"), table = "stopwords")
  })
  invisible(d)
}

contrib_eval <- function(d) {
  query <- data.frame(code = c("B1", "B2", "B3"),
                      name = c("Bhindi, fried", "Saag, boiled",
                               "Rice, boiled"))
  ref <- data.frame(code = paste0("R", 1:4),
                    name = c("Okra, fried", "Saag, boiled",
                             "Spinach, boiled", "Rice, boiled"))
  dec <- data.frame(query_code = query$code, query_name = query$name,
                    ref_code = c("R1", "R2", "R4"),
                    ref_name = c("Okra, fried", "Saag, boiled",
                                 "Rice, boiled"),
                    match_code = 1)
  fm_lexicon_evaluate(query, ref, "code", "name", "code", "name",
                      decisions = dec, current = fm_lexicon(),
                      new = suppressMessages(fm_lexicon(d)),
                      identity_min = 0.3)
}

quiet_contrib <- function(...) {
  tc <- textConnection(NULL, "w")
  sink(tc)
  on.exit({
    sink()
    close(tc)
  })
  suppressMessages(fm_lexicon_contribution(...))
}

test_that("a fresh copy has nothing to share", {
  d <- contrib_copy()
  expect_message(
    out <- fm_lexicon_contribution(d), # nolint: implicit_assignment_linter.
    "no rows that the package lexicon does not have"
  )
  expect_identical(out, character(0))
})

test_that("only rows not in the package are listed, by table", {
  d <- contrib_add(contrib_copy())
  txt <- quiet_contrib(d)
  expect_true(any(grepl("Suggested title: Lexicon: 2 synonyms, 1 stopwords",
                        txt, fixed = TRUE)))
  expect_identical(sum(txt == "## Rows"), 1L)
  expect_true("variant,canonical,context,source,scope" %in% txt)
  expect_true("bhindi,okra,,\"Example dictionary, 2026\",global" %in% txt)
  expect_true("tinned,Example list,IND" %in% txt)
  shipped <- fm_lexicon()$synonyms$variant[1]
  expect_false(any(startsWith(txt, paste0(shipped, ","))))
  expect_true(any(grepl("copy made from foodmatchr", txt, fixed = TRUE)))
})

test_that("table and scope choose the rows", {
  d <- contrib_add(contrib_copy())
  txt <- quiet_contrib(d, table = "stopwords")
  expect_false(any(grepl("synonyms.csv", txt, fixed = TRUE)))
  txt <- quiet_contrib(d, scope = "global")
  expect_false(any(grepl("stopwords.csv", txt, fixed = TRUE)))
  expect_message(fm_lexicon_contribution(d, scope = "THA"),
                 "for the tables and scopes chosen")
})

test_that("a changed package row is marked", {
  d <- contrib_copy()
  f <- file.path(d, "synonyms.csv")
  syn <- read.csv(f, colClasses = "character", na.strings = character(0))
  old <- syn$canonical[1]
  syn$canonical[1] <- "zzzchanged"
  write.csv(syn, f, row.names = FALSE, na = "")
  txt <- quiet_contrib(d)
  expect_true("Changes to rows of the package:" %in% txt)
  expect_true(any(grepl(paste0("(package: `", syn$variant[1], " -> ", old),
                        txt, fixed = TRUE)))
})

test_that("food names are left out unless examples = TRUE", {
  d <- contrib_add(contrib_copy())
  ev <- contrib_eval(d)
  txt <- quiet_contrib(d, evaluation = ev)
  expect_false(any(grepl("Bhindi, fried", txt, fixed = TRUE)))
  expect_true(any(grepl("Not included. Food names", txt, fixed = TRUE)))
  txt <- quiet_contrib(d, evaluation = ev, examples = TRUE)
  expect_true("| `bhindi -> okra` | Bhindi, fried | GAINED |" %in% txt)
  expect_false(any(grepl("Rice, boiled", txt, fixed = TRUE)))
  txt <- quiet_contrib(d, examples = TRUE)
  expect_true(any(grepl("no `evaluation` was given", txt, fixed = TRUE)))
})

test_that("the evaluation adds counts and verdict, without folder names", {
  d <- contrib_add(contrib_copy("secret_project_folder"))
  txt <- quiet_contrib(d, evaluation = contrib_eval(d))
  expect_true("| top candidate correct | 2 | 3 |" %in% txt)
  expect_true("Gained 1, lost 0, new wrong candidates 0." %in% txt)
  expect_true(any(startsWith(txt, "Verdict: ADOPT")))
  expect_false(any(grepl("secret_project_folder", txt, fixed = TRUE)))
  expect_true(any(grepl("new `project copy | scope", txt, fixed = TRUE)))
  txt <- quiet_contrib(d)
  expect_true(any(grepl("No evaluation given", txt, fixed = TRUE)))
})

test_that("the text can be written to a file", {
  d <- contrib_add(contrib_copy())
  f <- file.path(tempdir(), "contribution.md")
  unlink(f)
  expect_message(utils::capture.output(fm_lexicon_contribution(d, file = f)),
                 "Wrote")
  expect_identical(readLines(f, encoding = "UTF-8"),
                   unclass(quiet_contrib(d)))
  expect_error(quiet_contrib(d, file = f), "overwrite = TRUE")
  expect_no_error(quiet_contrib(d, file = f, overwrite = TRUE))
})

test_that("wrong inputs are refused", {
  d <- file.path(tempdir(), "contrib_empty")
  dir.create(d, showWarnings = FALSE)
  expect_error(fm_lexicon_contribution(d), "holds no lexicon tables")
  d <- contrib_copy()
  expect_error(fm_lexicon_contribution(d, evaluation = list()),
               "result of fm_lexicon_evaluate")
  expect_error(fm_lexicon_contribution(d, table = "nonsense"))
})

test_that("the result prints as plain text", {
  d <- contrib_add(contrib_copy())
  txt <- suppressMessages(fm_lexicon_contribution(d))
  expect_s3_class(txt, "fm_lexicon_contribution")
  out <- utils::capture.output(print(txt))
  expect_identical(out, unclass(txt))
})
