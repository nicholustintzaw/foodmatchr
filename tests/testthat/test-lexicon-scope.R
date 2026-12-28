# Lexicon scope and the lexicon record (#41)

# a project copy of the shipped lexicon with three country synonyms
scoped_copy <- function(name = "my_lexicon") {
  d <- file.path(tempfile(), name)
  dir.create(d, recursive = TRUE)
  file.copy(list.files(system.file("extdata", "lexicon",
                                   package = "foodmatchr"), full.names = TRUE),
            d)
  syn <- utils::read.csv(file.path(d, "synonyms.csv"),
                         stringsAsFactors = FALSE, na.strings = "")
  add <- syn[rep(1, 3), ]
  add$variant <- c("kolo", "bhindi", "khanom")
  add$canonical <- c("barley", "okra", "biscuit")
  add$context <- NA
  add$source <- "test"
  add$scope <- c("ETH", "IND", "tha")   # lower case is read as THA
  utils::write.csv(rbind(syn, add), file.path(d, "synonyms.csv"),
                   row.names = FALSE, na = "")
  d
}

test_that("scope takes three-letter codes only", {
  expect_error(fm_lexicon(scope = "VN"), "three-letter")
  expect_error(fm_lexicon(scope = c("VNM", "Viet Nam")), "Viet Nam")
  expect_silent(fm_lexicon(scope = NULL))
})

test_that("by default only global rows are used, with a message", {
  d <- scoped_copy()
  expect_message(fm_lexicon(d), "3 country rows not used")
  lex <- suppressMessages(fm_lexicon(d))
  expect_true(all(lex$synonyms$scope == "global"))
  expect_false(any(c("kolo", "bhindi", "khanom") %in% lex$synonyms$variant))
  sc <- attr(lex, "scopes")
  expect_identical(names(sc)[1], "global")
  expect_identical(sc[c("ETH", "IND", "THA")],
                   c(ETH = 1L, IND = 1L, THA = 1L))
})

test_that("named countries add their rows to the global rows", {
  d <- scoped_copy()
  expect_message(fm_lexicon(d, scope = c("tha", "IND")),
                 "1 country rows not used \\(ETH: 1\\)")
  lex <- suppressMessages(fm_lexicon(d, scope = c("tha", "IND")))
  expect_true(all(c("bhindi", "khanom") %in% lex$synonyms$variant))
  expect_false("kolo" %in% lex$synonyms$variant)
  expect_true(any(lex$synonyms$scope == "global"))
  f <- fm_facets(c("Bhindi, fried", "Kolo"), lexicon = lex)
  expect_identical(f$identity, c("okra", "kolo"))
})

test_that("a scope value that is not a three-letter code is reported", {
  d <- scoped_copy()
  syn <- utils::read.csv(file.path(d, "synonyms.csv"),
                         stringsAsFactors = FALSE, na.strings = "")
  syn$scope[syn$variant == "bhindi"] <- "IN"
  utils::write.csv(syn, file.path(d, "synonyms.csv"), row.names = FALSE,
                   na = "")
  expect_message(
    expect_message(fm_lexicon(d), "3 country rows not used"),
    "not three-letter country codes \\(IN\\)")
})

test_that("a country with no rows gives a message", {
  expect_message(fm_lexicon(scope = "LAO"), "no rows for LAO")
  lex <- suppressMessages(fm_lexicon(scope = "LAO"))
  expect_true(all(lex$synonyms$scope == "global"))
  expect_message(fm_lexicon(scope = c("LAO", "MMR")), "for them")
})

test_that("the lexicon record names the lexicon, scope and fingerprint", {
  id <- attr(fm_lexicon(), "lexicon_id")
  expect_match(id, paste0("^shipped ",
                          as.character(utils::packageVersion("foodmatchr")),
                          " \\| scope: global \\| [0-9a-f]{8}$"))
  d <- scoped_copy("my_lexicon")
  id2 <- attr(suppressMessages(fm_lexicon(d, scope = c("THA", "ETH"))),
              "lexicon_id")
  expect_match(id2, "^project copy: my_lexicon \\| scope: global, ETH, THA \\|")
  # the folder name only, never the full path
  expect_false(grepl(dirname(d), id2, fixed = TRUE))
})

test_that("the fingerprint follows the contents, not the line endings", {
  d <- scoped_copy()
  fp <- .fm_lexicon_fingerprint(d)
  expect_identical(.fm_lexicon_fingerprint(d), fp)
  f <- file.path(d, "stopwords.csv")
  txt <- readLines(f)
  con <- file(f, "wb")
  writeLines(txt, con, sep = "\r\n")
  close(con)
  expect_identical(.fm_lexicon_fingerprint(d), fp)
  writeLines(c(txt, "newword,test,global"), f)
  expect_false(identical(.fm_lexicon_fingerprint(d), fp))
})

test_that("print shows the record and the rows by scope", {
  d <- scoped_copy()
  lex <- suppressMessages(fm_lexicon(d))
  out <- capture.output(print(lex))
  expect_true(any(grepl("lexicon     : project copy: my_lexicon", out,
                        fixed = TRUE)))
  expect_true(any(grepl("ETH (1), IND (1), THA (1)", out, fixed = TRUE)))
})

test_that("facets and matches keep the record; mixed lexicons warn", {
  lex <- fm_lexicon()
  id <- attr(lex, "lexicon_id")
  q <- fm_facets(c("Okra, boiled", "Rice"), lexicon = lex)
  r <- fm_facets(c("Okra, raw", "Rice, white"), lexicon = lex)
  expect_identical(attr(q, "lexicon_id"), id)
  m <- expect_silent(fm_match(q, r, identity_min = 0.3, lexicon = lex))
  expect_identical(m$settings$lexicon, id)
  expect_output(print(m), "lexicon           : shipped")

  other <- suppressMessages(fm_lexicon(scoped_copy("other")))
  r2 <- fm_facets(c("Okra, raw", "Rice, white"), lexicon = other)
  expect_warning(fm_match(q, r2, identity_min = 0.3, lexicon = lex),
                 "different lexicons")
  m2 <- suppressWarnings(fm_match(q, r2, identity_min = 0.3, lexicon = lex))
  expect_match(m2$settings$lexicon, "^query: shipped .*; reference: project ")
  # facets without a record (made by an older version) are not compared
  attr(r2, "lexicon_id") <- NULL
  expect_silent(fm_match(q, r2, identity_min = 0.3, lexicon = lex))
})

test_that("the review workbook and the decision log keep the record", {
  skip_if_not_installed("openxlsx")
  q <- fm_facets(c("Okra, boiled", "Rice"))
  r <- fm_facets(c("Okra, raw", "Rice, white"))
  m <- fm_match(q, r, identity_min = 0.3)
  f <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f))
  expect_identical(.fm_setting(f, "lexicon"), m$settings$lexicon)
  x <- openxlsx::read.xlsx(f, "review")
  i <- which(x$row_type == "candidate" & x$rank == 1)
  x$select_final[i] <- 1; x$match_code[i] <- 2
  wb <- openxlsx::loadWorkbook(f)
  openxlsx::writeData(wb, "review", x)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  lg <- suppressMessages(fm_review_import(f))$log
  expect_true(all(lg$lexicon == m$settings$lexicon))
  expect_identical(match("lexicon", names(lg)),
                   match("reference_version", names(lg)) + 1L)
  # an older workbook without the record: empty
  st <- openxlsx::read.xlsx(f, "settings")
  wb <- openxlsx::loadWorkbook(f)
  openxlsx::removeWorksheet(wb, "settings")
  openxlsx::addWorksheet(wb, "settings")
  openxlsx::writeData(wb, "settings", st[st$setting != "lexicon", ])
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  expect_true(all(is.na(suppressMessages(fm_review_import(f))$log$lexicon)))
})

test_that("fm_lexicon_scopes() lists the scopes and where they are used", {
  s <- fm_lexicon_scopes()
  expect_named(s, c("scope", "rows", "tables", "used"))
  expect_identical(s$scope, "global")
  expect_identical(s$used, "always")
  expect_identical(s$rows, sum(attr(fm_lexicon(), "scopes")))

  d <- scoped_copy()
  syn <- utils::read.csv(file.path(d, "synonyms.csv"),
                         stringsAsFactors = FALSE, na.strings = "")
  syn$scope[syn$variant == "kolo"] <- "Ethiopia"
  utils::write.csv(syn, file.path(d, "synonyms.csv"), row.names = FALSE,
                   na = "")
  s <- fm_lexicon_scopes(d)
  expect_identical(s$scope[1], "global")
  expect_identical(s$used[s$scope == "IND"], "when named in scope")
  expect_identical(s$tables[s$scope == "THA"], "synonyms (1)")
  expect_identical(s$used[s$scope == "ETHIOPIA"],
                   "never: not a three-letter code")
})
