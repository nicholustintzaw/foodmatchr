ex <- function(f) {
  read.csv(system.file("extdata", "examples", f, package = "foodmatchr"),
           colClasses = "character")
}
q <- fm_facets(ex("example_diet.csv"), code = "code", name = "name_en",
               source = "diet")
r <- fm_facets(ex("example_reference.csv"), code = "code",
               name = "name_en", source = "reference")
m <- fm_match(q, r, identity_min = 0.3, k = 5)
top <- function(code) {
  m$candidates[m$candidates$query_code == code & m$candidates$rank == 1, ]
}

test_that("candidates carry the reference code and are ranked per item", {
  expect_s3_class(m, "fm_candidates")
  expect_true(all(m$candidates$ref_code %in% r$code))
  expect_true(all(c("ref_code", "ref_name", "rank", "identity_score",
                    "form_score", "other_score", "total", "form_gap") %in%
                    names(m$candidates)))
  expect_true(all(tapply(m$candidates$rank, m$candidates$query_code, min) == 1))
  expect_lte(max(m$candidates$rank), 5)
})

test_that("identity comes before cooking method (egg rule)", {
  # not "Poached eggs" / "Egg salad"
  expect_identical(top("D002")$ref_name, "Hen eggs")
})

test_that("rare words, qualifiers and compounds work", {
  expect_identical(top("D003")$ref_name, "Salmon (fish)")
  expect_identical(top("D004")$ref_name, "Red amaranth leaves")
  expect_identical(top("D010")$ref_name, "Beetroot")
  expect_identical(top("D005")$ref_name, "Cassava flour")
})

test_that("form gap is flagged when the reference is generic", {
  expect_match(top("D006")$form_gap, "cooking: boiled -> generic")
})

test_that("compound words glue in either word order on both sides", {
  qq <- fm_facets(c("Bean, mung bean, dried", "Mungbean sprouts"),
                  source = "diet")
  rr <- fm_facets(data.frame(code = c("5048", "5006"),
                             name_en = c("Mung beans (not eaten with the pod)",
                                         "Beans (not eaten with the pod)")),
                  code = "code", name = "name_en")
  mm <- fm_match(qq, rr, identity_min = 0.3)
  expect_identical(
    mm$candidates$ref_code[mm$candidates$query_code == "1" &
                             mm$candidates$rank == 1],
    "5048"
  )
})

test_that("raw implies fresh: dried reference ranks below generic", {
  expect_identical(top("D009")$ref_name, "Banana")
  expect_identical(top("D009")$form_gap, "")
})

test_that("items failing the identity gate stop at stage (a)", {
  qq <- fm_facets("Durian, raw", source = "diet")
  mm <- fm_match(qq, r, identity_min = 0.3, string_fallback = FALSE)
  expect_identical(nrow(mm$candidates), 0L)
  expect_identical(mm$no_identity_match$stage_failed, "a_identity")
})

test_that("optional form filters remove candidates", {
  m2 <- fm_match(q, r, identity_min = 0.3, form_min = 1)
  expect_true(all(m2$candidates$form_score >= 1))
  m3 <- fm_match(q, r, identity_min = 0.3, drop_conflict = TRUE)
  expect_false(any(m3$candidates$form_conflict))
})

test_that("fm_rerank re-ranks without re-matching", {
  rs <- fm_rerank(m$candidates, sort = "lexicographic")
  expect_identical(nrow(rs), nrow(m$candidates))
  expect_true(all(tapply(rs$rank, rs$query_code, min) == 1))
})

test_that("fm_match and fm_compare_facets take the reference list as `ref`", {
  m2 <- fm_match(query = q, ref = r, identity_min = 0.3, k = 5)
  # not the whole object: settings$run_at holds the time of the run
  expect_identical(m2$candidates, m$candidates)
  expect_identical(m2$no_identity_match, m$no_identity_match)
  expect_identical(fm_compare_facets(query = "boiled", ref = NA),
                   "ref_not_stated")
})

test_that("processing tag decides between same-name reference items", {
  ref <- fm_facets(data.frame(code = c("P", "U"),
                              name = c("Pork meat", "Pork meat"),
                              tag1 = c("Processed meat",
                                       "Not processed meat (fresh meat)"),
                              stringsAsFactors = FALSE),
                   code = "code", name = "name", descriptors = "tag1")
  q <- fm_facets(c("Pork, lean, boiled", "Pork, smoked"))
  m <- fm_match(q, ref, identity_min = 0.3)
  top <- m$candidates[m$candidates$rank == 1, ]
  expect_identical(top$ref_code[top$query_code == "1"], "U")
  expect_identical(top$ref_code[top$query_code == "2"], "P")
  expect_true("state_processing" %in% names(m$candidates))
})

test_that("implied-vs-implied facets carry no evidence", {
  q <- fm_facets("Rice, raw")
  r <- fm_facets(data.frame(code = c("W", "G"), name = c("Rice", "Rice"),
                            tag1 = c("Whole", NA), stringsAsFactors = FALSE),
                 code = "code", name = "name", descriptors = "tag1")
  m <- fm_match(q, r, identity_min = 0.3)$candidates
  # stated tag vs implied
  expect_identical(m$state_physical[m$ref_code == "W"], "match")
  # implied vs implied
  expect_identical(m$state_physical[m$ref_code == "G"], "both_not_stated")
})
