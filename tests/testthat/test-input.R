test_that("fm_check_input flags bilingual, numeric codes and duplicates", {
  df <- data.frame(code = c(1, 2, 2),
                   name_en = c("Papaya, fresh/ ፑፓያ", "Teff, flour",
                               "Teff flour"),
                   stringsAsFactors = FALSE)
  out <- suppressMessages(capture.output({
    res <- fm_check_input(df, "code", "name_en")
  }))
  expect_true(all(c("code_not_text", "non_latin_in_english", "bilingual_name",
                    "code_multiple_names") %in% res$check))
})

test_that("clean input reports no issues", {
  df <- data.frame(code = c("A1", "A2"),
                   name_en = c("Rice, boiled", "Hen eggs"),
                   stringsAsFactors = FALSE)
  capture.output({
    res <- fm_check_input(df, "code", "name_en")
  })
  expect_identical(nrow(res), 0L)
  # the English-name column is given as `name`
  capture.output({
    res2 <- fm_check_input(df, code = "code", name = "name_en")
  })
  expect_identical(res2, res)
})

test_that("lexicon and match codes load", {
  lex <- fm_lexicon()
  expect_true(all(c("cooking", "preservation", "physical") %in%
                    lex$facet_terms$facet))
  expect_true(all(c(1, 2, 3, 4, 5, 9, 0) %in% fm_match_codes()$code))
})

test_that("fm_match requires a user-set identity cut-off", {
  expect_error(fm_match(NULL, NULL), "identity_min")
})

test_that("fm_check_input result is a data frame that prints a summary", {
  df <- data.frame(code = c(1, 2), name_en = c("Rice", "Rice"),
                   stringsAsFactors = FALSE)
  capture.output({
    res <- fm_check_input(df, code = "code", name = "name_en")
  })
  expect_s3_class(res, c("fm_input_check", "data.frame"))
  expect_output(print(res), "<fm_input_check>")
  expect_output(print(res), "code_not_text")
})
