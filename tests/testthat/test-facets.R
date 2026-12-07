test_that("fm_clean keeps word boundaries and drops noise", {
  expect_equal(fm_clean("Beef meat, lean, ca. 5% fat, boiled* (without salt), drained"),
               "beef meat lean ca fat boiled without salt drained")
  expect_equal(fm_clean("Asgourd [Part 1: ribs only], raw"), "asgourd raw")
})

test_that("cooking, preservation and physical form are separated from identity", {
  f <- fm_facets("Broad beans, whole, dried, roasted, boiled")
  expect_equal(f$identity, "broad bean")
  expect_equal(f$preservation, "dried")
  expect_setequal(strsplit(f$cooking, "|", fixed = TRUE)[[1]], c("roasted", "boiled"))
  expect_equal(f$physical, "whole")
})

test_that("multi-word terms win over single words", {
  f <- fm_facets("Amaranth, red, boiled drained")
  expect_equal(f$cooking, "boiled")
  expect_equal(f$identity, "amaranth red")
})

test_that("food-like form words stay in identity", {
  expect_equal(fm_facets("Bread")$identity, "bread")
  f <- fm_facets("Cassava, flour")
  expect_equal(f$identity, "cassava flour")
  expect_equal(f$physical, "flour")
})

test_that("bracket words become qualifiers on either side", {
  f <- fm_facets("Salmon (fish)")
  expect_equal(f$identity_qualifier, "fish")
  expect_true(is.na(fm_facets("Fish, Salmon, raw")$identity_qualifier))
})

test_that("the same parser treats diet and reference names alike", {
  d <- fm_facets("Egg, hen, poached", source = "diet")
  r <- fm_facets("Poached eggs", source = "reference")
  expect_equal(d$cooking, r$cooking)
  expect_true("egg" %in% strsplit(r$identity, " ")[[1]])
})

test_that("context synonyms map animal to meat except for dairy", {
  expect_equal(fm_facets("Blood, cow, boiled")$identity, "blood beef")
  expect_match(fm_facets("Milk, cow, whole")$identity, "cow")
})

test_that("data-frame input keeps codes as text", {
  df <- data.frame(code = c("010051", "010081"), name_en = c("Barley, boiled", "Barley, roasted"),
                   stringsAsFactors = FALSE)
  f <- fm_facets(df, source = "diet")
  expect_s3_class(f, "fm_facets")
  expect_equal(f$code, c("010051", "010081"))
  expect_equal(f$cooking, c("boiled", "roasted"))
})

test_that("whole milk is full fat, whole grain is a physical form", {
  f <- fm_facets(c("Milk, cow, fresh, no sugar, whole", "Maize, whole kernel"))
  expect_equal(f$fat, c("high", NA))
  expect_equal(f$physical, c(NA, "whole"))
})

test_that("descriptor columns separate items that share a name", {
  df <- data.frame(code = c("98007", "98008", "96492", "96493", "300606"),
                   name = c("Acidophilus milk", "Acidophilus milk", "Achi seeds", "Achi seeds", "Abak (palm fruit)"),
                   tag1 = c("High fat", "Low fat", "Whole", "Ground or powdered", "Not red"),
                   tag2 = c("NULL", "NULL", "NULL", "NULL", "NULL"), stringsAsFactors = FALSE)
  f <- fm_facets(df, code = "code", name = "name", descriptors = c("tag1", "tag2"))
  expect_equal(f$fat[1:2], c("high", "low"))
  expect_equal(f$physical[3:4], c("whole", "powder"))
  expect_equal(f$descriptor[5], "Not red")             # shown to reviewers ...
  expect_false(grepl("red", f$identity[5]))
})

test_that("facet comparison distinguishes not-stated from conflict", {
  expect_equal(
    fm_compare_facets(c("boiled", "raw", "boiled", NA, NA, "roasted|boiled"),
                      c("boiled", "fried", NA, "fried", NA, "boiled")),
    c("match", "conflict", "ref_not_stated", "query_not_stated", "both_not_stated", "match"))
})

test_that("descriptor map sets processing and physical facets from tags", {
  ref <- data.frame(code = c("A", "B", "C", "D", "E"),
                    name_master = c("Beef meat", "Beef meat", "Cumin seeds", "Cumin seeds", "Bell pepper"),
                    tag1 = c("Not processed meat (fresh meat)", "Processed meat", "Whole",
                             "Ground or powdered", "Another color"),
                    stringsAsFactors = FALSE)
  f <- fm_facets(ref, code = "code", name = "name_master", descriptors = "tag1")
  expect_equal(f$processing[1:2], c("unprocessed", "processed"))
  expect_equal(f$physical[3:4], c("whole", "powder"))
  expect_equal(f$identity[1], f$identity[2])          # tag does not leak into identity
  expect_true(is.na(f$identity_qualifier[5]))         # placeholder ignored
  expect_true(all(is.na(f$implied[1:4])))             # stated, not implied
})

test_that("implied facets balance the diet side", {
  f <- fm_facets(c("Beef, boiled", "Beef, dried", "Chinese sausage, raw",
                   "Egg, duck, raw", "Coriander seeds", "Rice flour", "Broth, chicken"))
  expect_equal(f$processing, c("unprocessed", "processed", "processed", NA, NA, NA, NA))
  expect_equal(f$implied[1], "processing=unprocessed")
  expect_equal(f$physical[5], "whole")
  expect_equal(f$physical[6], "flour")                # stated form wins
  expect_true(grepl("sausage", f$identity[3]))
})

test_that("ground meat is minced, not powder; except words see stop words", {
  f <- fm_facets(c("Ground beef", "Cumin, ground", "Beef fat", "Beef, dried"))
  expect_equal(f$physical[1:2], c("minced", "powder"))
  expect_true(is.na(f$processing[3]))
  expect_equal(f$implied[4], "processing<-preservation")
})

test_that("a fat level does not block the meat default", {
  f <- fm_facets(c("Pork, medium fat meat, raw", "Minced meat, pork"))
  expect_equal(f$processing, c("unprocessed", "unprocessed"))
  expect_equal(f$fat[1], "medium")
  expect_true(grepl("minced", f$identity[2]))
})
