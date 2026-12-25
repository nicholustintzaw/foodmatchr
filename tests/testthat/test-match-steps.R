# Unit tests for the internal steps of fm_match() (match_steps.R).

lex <- fm_lexicon()
q <- fm_facets(c("rice boiled", "hen egg", "", "rcie"), source = "q")
r <- fm_facets(c("rice", "rice flour", "egg hen", "salad egg"), source = "r")
ix <- .fm_identity_index(q, r, lex)

test_that("missing facet columns are added as empty", {
  x <- data.frame(code = "A")
  out <- .fm_fill_facets(x)
  expect_true(all(c(.fm_facet_cols, "implied") %in% names(out)))
  expect_true(all(is.na(out$implied)))
  y <- .fm_fill_facets(data.frame(code = "A", cooking = "boiled"))
  expect_identical(y$cooking, "boiled")
})

test_that("tokens are split on spaces; empty texts have none", {
  expect_identical(.fm_split_tok(c("a b", "", NA)),
                   list(c("a", "b"), character(0), character(0)))
})

test_that("index: tokens, weights and inverted index", {
  expect_length(ix$q_tok, 4)
  expect_length(ix$r_w, 4)
  expect_identical(ix$q_tok[[3]], character(0))
  expect_true(all(ix$inv[["rice"]] %in% c(1L, 2L)))
  expect_identical(ix$r_str[3], paste(sort(ix$r_tok[[3]]), collapse = " "))
  # a rare word weighs more than a common one
  expect_gt(ix$idf[["flour"]], ix$idf[["rice"]])
  # unknown words get the largest weight; qualifiers a quarter of it
  w <- .fm_token_weights(c("unknownword", "rice"), "rice", ix)
  expect_identical(unname(w[1]), ix$max_idf)
  expect_identical(unname(w[2]), ix$idf[["rice"]] * 0.25)
})

test_that("token scores are between 0 and 1, best for the exact item", {
  qt <- ix$q_tok[[2]]
  sc <- .fm_token_scores(qt, .fm_token_weights(qt, character(0), ix),
                         c(3L, 4L), ix)
  expect_length(sc, 2)
  expect_true(all(sc >= 0 & sc <= 1))
  expect_gt(sc[1], sc[2])
  expect_identical(.fm_token_scores(qt, 1, integer(0), ix), numeric(0))
})

test_that("identity stage: candidates, string fallback and no match", {
  a <- .fm_identity_stage(ix, 0.3, 0.25, TRUE)
  expect_identical(a$no_id, c(FALSE, FALSE, TRUE, FALSE))
  expect_true(all(a$cand$identity_score >= 0.3))
  expect_identical(unique(a$cand$channel[a$cand$q_index == 4]),
                   "string_fallback")
  expect_null(.fm_identity_one(3, ix, 0.3, 0.25, TRUE))
  expect_null(.fm_identity_one(4, ix, 0.3, 0.25, FALSE))
  # identity_min = 1 keeps only exact identities ("rice boiled" = "rice":
  # boiled is a cooking word; "hen egg" = "egg hen")
  exact <- .fm_identity_stage(ix, 1, 0, FALSE)
  expect_identical(exact$no_id, c(FALSE, FALSE, TRUE, TRUE))
  expect_true(all(exact$cand$identity_score == 1))
  sc <- list(pool = integer(0))
  expect_identical(.fm_string_fallback("zzz", ix, 0.3, sc), sc)
})

test_that("facet stage and filters", {
  a <- .fm_identity_stage(ix, 0.3, 0.25, TRUE)
  cand <- .fm_facet_stage(a$cand, q, r)
  expect_true(all(paste0("state_", c(.fm_form_facets, .fm_other_facets)) %in%
                    names(cand)))
  expect_true(all(c("form_score", "other_score", "form_conflict",
                    "form_gap") %in% names(cand)))
  expect_identical(.fm_filter_cands(cand, NULL, FALSE, NULL), cand)
  expect_identical(nrow(.fm_filter_cands(cand, 2, FALSE, NULL)), 0L)
  expect_false(any(.fm_filter_cands(cand, NULL, TRUE, NULL)$form_conflict))
})

test_that("output tables", {
  a <- .fm_identity_stage(ix, 0.3, 0.25, TRUE)
  cand <- .fm_facet_stage(a$cand, q, r)
  out <- .fm_candidate_table(cand, q, r)
  expect_identical(names(out)[1:4],
                   c("query_code", "query_name", "ref_code", "ref_name"))
  expect_false(any(c("q_index", "r_index") %in% names(out)))
  expect_true(all(c("q_cooking", "r_cooking", "r_descriptor") %in%
                    names(out)))
  nim <- .fm_no_match_table(q, a$no_id, 1L)
  expect_identical(nim$stage_failed, c("a_identity", "b_c_filters"))
  expect_s3_class(nim, "data.frame", exact = TRUE)
})
