# Print methods and the schema row builder, which other tests do not reach.

test_that("print.fm_facets: header, source and at most 10 rows", {
  f <- fm_facets(paste("food", seq_len(12)), source = "diet")
  expect_output(print(f), "<fm_facets> 12 items \\| source: diet")
  expect_output(print(f), "\\.\\.\\. 2 more rows")
  out <- utils::capture.output(print(f))
  expect_false(any(grepl("name_clean", out, fixed = TRUE)))
  expect_output(expect_invisible(print(f)))
  short <- fm_facets("Rice")
  expect_output(print(short), "<fm_facets> 1 items\\n")
  expect_false(any(grepl("more rows",
                         utils::capture.output(print(short)), fixed = TRUE)))
})

test_that("print.fm_lexicon: counts of each table", {
  lex <- fm_lexicon()
  expect_output(print(lex), "<fm_lexicon>")
  expect_output(print(lex),
                paste0("facet terms : ", nrow(lex$facet_terms), " "))
  expect_output(print(lex), paste0("implied     : ",
                                   NROW(lex$implied_facets), " rules"))
  expect_output(expect_invisible(print(lex)))
})

test_that("print.fm_review_import: counts and the items with errors", {
  rep <- data.frame(query_code = sprintf("Q%02d", 1:13),
                    status = c("imported", "open", rep("error", 11)),
                    reason = c("", "no selection", rep("bad code", 11)))
  x <- structure(list(log = data.frame(a = 1),
                      report = rep,
                      summary = table(factor(rep$status,
                                             levels = c("imported", "open",
                                                        "error")))),
                 class = "fm_review_import")
  expect_output(print(x), "with errors +: 11")
  expect_output(print(x), "Q03 +bad code")
  expect_output(print(x), "\\.\\.\\. 1 more items with errors")
  ok <- x
  ok$report <- rep[1:2, ]
  ok$summary <- table(factor(ok$report$status,
                             levels = c("imported", "open", "error")))
  out <- utils::capture.output(print(ok))
  expect_false(any(grepl("bad code", out, fixed = TRUE)))
  expect_output(expect_invisible(print(ok)))
})

test_that("schema rows have every field, with defaults", {
  r <- .fm_col("x", "reviewer", "reviewer")
  expect_named(r, c("column", "group", "filled_by", "type", "required",
                    "keep", "front", "option", "meaning"))
  expect_identical(r$type, "")
  expect_false(r$required)
  expect_false(r$keep)
  expect_false(r$front)
  expect_identical(r$option, "")
  expect_true(is.na(r$meaning))
  expect_named(.fm_review_schema, names(r))
})
