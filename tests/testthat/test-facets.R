test_that("fm_clean keeps word boundaries and drops noise", {
  expect_identical(
    fm_clean("Beef meat, lean, ca. 5% fat, boiled* (without salt), drained"),
    "beef meat lean ca fat boiled without salt drained"
  )
  expect_identical(fm_clean("Asgourd [Part 1: ribs only], raw"), "asgourd raw")
})

test_that(
  "cooking, preservation and physical form are separated from identity", {
  f <- fm_facets("Broad beans, whole, dried, roasted, boiled")
  expect_identical(f$identity, "broad bean")
  expect_identical(f$preservation, "dried")
  expect_setequal(strsplit(f$cooking, "|", fixed = TRUE)[[1]],
                  c("roasted", "boiled"))
  expect_identical(f$physical, "whole")
})

test_that("multi-word terms win over single words", {
  f <- fm_facets("Amaranth, red, boiled drained")
  expect_identical(f$cooking, "boiled")
  expect_identical(f$identity, "amaranth red")
})

test_that("food-like form words stay in identity", {
  expect_identical(fm_facets("Bread")$identity, "bread")
  f <- fm_facets("Cassava, flour")
  expect_identical(f$identity, "cassava flour")
  expect_identical(f$physical, "flour")
})

test_that("bracket words become qualifiers on either side", {
  f <- fm_facets("Salmon (fish)")
  expect_identical(f$identity_qualifier, "fish")
  expect_true(is.na(fm_facets("Fish, Salmon, raw")$identity_qualifier))
})

test_that("the same parser treats diet and reference names alike", {
  d <- fm_facets("Egg, hen, poached", source = "diet")
  r <- fm_facets("Poached eggs", source = "reference")
  expect_identical(d$cooking, r$cooking)
  expect_true("egg" %in% strsplit(r$identity, " ", fixed = TRUE)[[1]])
})

test_that("context synonyms map animal to meat except for dairy", {
  expect_identical(fm_facets("Blood, cow, boiled")$identity, "blood beef")
  expect_match(fm_facets("Milk, cow, whole")$identity, "cow")
})

test_that("data-frame input keeps codes as text", {
  df <- data.frame(code = c("010051", "010081"),
                   name_en = c("Barley, boiled", "Barley, roasted"),
                   stringsAsFactors = FALSE)
  f <- fm_facets(df, code = "code", name = "name_en", source = "diet")
  expect_s3_class(f, "fm_facets")
  expect_identical(f$code, c("010051", "010081"))
  expect_identical(f$cooking, c("boiled", "roasted"))
  # a data frame needs both column names: there are no defaults
  expect_error(fm_facets(df), "`code` and `name` must be given")
  expect_error(fm_facets(df, code = "code"), "`code` and `name`")
})

test_that("whole milk is full fat, whole grain is a physical form", {
  f <- fm_facets(c("Milk, cow, fresh, no sugar, whole", "Maize, whole kernel"))
  expect_identical(f$fat, c("high", NA))
  expect_identical(f$physical, c(NA, "whole"))
})

test_that("descriptor columns separate items that share a name", {
  df <- data.frame(code = c("98007", "98008", "96492", "96493", "300606"),
                   name = c("Acidophilus milk", "Acidophilus milk",
                            "Achi seeds", "Achi seeds", "Abak (palm fruit)"),
                   tag1 = c("High fat", "Low fat", "Whole",
                            "Ground or powdered", "Not red"),
                   tag2 = c("NULL", "NULL", "NULL", "NULL", "NULL"),
                   stringsAsFactors = FALSE)
  f <- fm_facets(df, code = "code", name = "name",
                 descriptors = c("tag1", "tag2"))
  expect_identical(f$fat[1:2], c("high", "low"))
  expect_identical(f$physical[3:4], c("whole", "powder"))
  expect_identical(f$descriptor[5], "Not red")         # shown to reviewers ...
  expect_false(grepl("red", f$identity[5], fixed = TRUE))
})

test_that("facet comparison distinguishes not-stated from conflict", {
  expect_identical(
    fm_compare_facets(c("boiled", "raw", "boiled", NA, NA, "roasted|boiled"),
                      c("boiled", "fried", NA, "fried", NA, "boiled")),
    c("match", "conflict", "ref_not_stated", "query_not_stated",
      "both_not_stated", "match"))
})

test_that("descriptor map sets processing and physical facets from tags", {
  ref <- data.frame(code = c("A", "B", "C", "D", "E"),
                    name_master = c("Beef meat", "Beef meat", "Cumin seeds",
                                    "Cumin seeds", "Bell pepper"),
                    tag1 = c("Not processed meat (fresh meat)",
                             "Processed meat", "Whole",
                             "Ground or powdered", "Another color"),
                    stringsAsFactors = FALSE)
  f <- fm_facets(ref, code = "code", name = "name_master", descriptors = "tag1")
  expect_identical(f$processing[1:2], c("unprocessed", "processed"))
  expect_identical(f$physical[3:4], c("whole", "powder"))
  # tag does not leak into identity
  expect_identical(f$identity[1], f$identity[2])
  expect_true(is.na(f$identity_qualifier[5]))         # placeholder ignored
  expect_true(all(is.na(f$implied[1:4])))             # stated, not implied
})

test_that("implied facets balance the diet side", {
  f <- fm_facets(c("Beef, boiled", "Beef, dried", "Chinese sausage, raw",
                   "Egg, duck, raw", "Coriander seeds", "Rice flour",
                   "Broth, chicken"))
  expect_identical(f$processing,
                   c("unprocessed", "processed", "processed", NA, NA, NA, NA))
  expect_identical(f$implied[1], "processing=unprocessed")
  expect_identical(f$physical[5], "whole")
  expect_identical(f$physical[6], "flour")            # stated form wins
  expect_true(grepl("sausage", f$identity[3], fixed = TRUE))
})

test_that("ground meat is minced, not powder; except words see stop words", {
  f <- fm_facets(c("Ground beef", "Cumin, ground", "Beef fat", "Beef, dried"))
  expect_identical(f$physical[1:2], c("minced", "powder"))
  expect_true(is.na(f$processing[3]))
  expect_identical(f$implied[4], "processing<-preservation")
})

test_that("a fat level does not block the meat default", {
  f <- fm_facets(c("Pork, medium fat meat, raw", "Minced meat, pork"))
  expect_identical(f$processing, c("unprocessed", "unprocessed"))
  expect_identical(f$fat[1], "medium")
  expect_true(grepl("minced", f$identity[2], fixed = TRUE))
})

# ---- plurals and two-word foods (#48) ----------------------------------------

test_that("plural rule keeps -ve, -ch, -sh, -x and -ss words whole", {
  expect_identical(
    .fm_singular(c("olives", "cloves", "chives", "peaches", "vetches",
                   "radishes", "boxes", "glasses", "tomatoes", "cherries",
                   "lentils", "asparagus", "couscous")),
    c("olive", "clove", "chive", "peach", "vetch", "radish", "box", "glass",
      "tomato", "cherry", "lentil", "asparagus", "couscous"))
})

test_that("irregular plurals and words that only look plural", {
  expect_identical(
    .fm_singular(c("leaves", "loaves", "halves", "calves", "geese",
                   "quiches", "molasses", "species")),
    c("leaf", "loaf", "half", "calf", "goose", "quiche", "molasses",
      "species"))
})

test_that("two words that form a known food word are joined", {
  f <- fm_facets(c("Cow peas, dry", "Cowpeas", "Chick peas", "Pea nuts"))
  expect_identical(f$identity, c("cowpea", "cowpea", "chickpea", "peanut"))
  expect_identical(f$food_group, c("pulse", "pulse", "pulse", "oilseed"))
  # "cow" alone is still beef, and "cow milk" stays milk
  expect_identical(fm_facets(c("Cow meat", "Cow milk"))$identity,
                   c("beef meat", "cow milk"))
  expect_identical(.fm_join_foods(c("cow", "pea"), data.frame(word = "x")),
                   c("cow", "pea"))
  expect_identical(.fm_join_foods("pea", data.frame(word = "pea")), "pea")
})

test_that("the words of a joined food word still trigger implied facets", {
  f <- fm_facets(c("Hemp seeds", "Melon seeds", "Cow peas, dried"))
  expect_identical(f$identity, c("hempseed", "melonseed", "cowpea"))
  expect_identical(f$physical, rep("whole", 3))
  # cowpea is a pulse, not processed meat
  expect_true(is.na(f$processing[3]))
  expect_identical(.fm_join_parts(c("hemp", "seed", "oil"),
                                  data.frame(word = "hempseed")),
                   c("hemp", "seed"))
  expect_identical(.fm_join_parts("seed", data.frame(word = "seed")),
                   character(0))
})
