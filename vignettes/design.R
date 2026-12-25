## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## -----------------------------------------------------------------------------
library(foodmatchr) # nolint: library_require_linter. vignette setup
diet <- read.csv(system.file("extdata", "examples", "example_diet.csv",
                             package = "foodmatchr"),
                 colClasses = "character")
fm_check_input(diet, code = "code", name = "name_en",
               name_local = "name_local")

## -----------------------------------------------------------------------------
ref <- read.csv(system.file("extdata", "examples", "example_reference.csv",
                            package = "foodmatchr"),
                colClasses = "character")
fd <- fm_facets(diet, code = "code", name = "name_en", source = "diet")
fr <- fm_facets(ref,  code = "code", name = "name_en", source = "reference")
fd[, c("name", "identity", "cooking", "preservation", "physical", "fat")]
fr[, c("name", "identity", "identity_qualifier",
       "cooking", "preservation", "physical")]

## -----------------------------------------------------------------------------
fm_compare_facets(query = c("boiled", "raw",   "boiled", NA,      NA),
                  ref   = c("boiled", "fried", NA,       "fried", NA))

## -----------------------------------------------------------------------------
r2 <- fm_facets(data.frame(code = c("P", "U"), name = "Pork meat",
                           tag1 = c("Processed meat",
                                    "Not processed meat (fresh meat)")),
                code = "code", name = "name", descriptors = "tag1")
d2 <- fm_facets(c("Pork, lean, boiled", "Pork, smoked"))
fm_match(d2, r2, identity_min = 0.3)$candidates[, c("query_name", "ref_code",
  "r_descriptor", "rank", "state_processing", "total")]

## -----------------------------------------------------------------------------
fm_match_codes()

