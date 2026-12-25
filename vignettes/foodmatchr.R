## ----setup, include = FALSE-----------------------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>",
                      message = FALSE, warning = FALSE)
library(knitr) # nolint: library_require_linter. vignette setup
options(knitr.kable.NA = "", width = 100)
fig <- function(f) knitr::include_graphics(file.path("figures", f))

## ----fig1, echo=FALSE, out.width="85%", fig.alt="Flowchart of the workflow: query and reference lists, step 0 preparation, step 1 matching unit and scope, steps 2 to 4 facets, matching and review workbook, step 5 review QC after every round, step 6 consolidation"----
fig("pkg_fig1_workflow.png")

## ----install, eval=FALSE--------------------------------------------------------------------------
# # install.packages("remotes")
# remotes::install_github("nicholustintzaw/foodmatchr")

## ----data-----------------------------------------------------------------------------------------
library(foodmatchr) # nolint: library_require_linter. vignette setup
ex <- function(f) {
  read.csv(system.file("extdata", "examples", f, package = "foodmatchr"),
           colClasses = "character")
}
query <- ex("example_diet.csv")
ref   <- ex("example_reference.csv")
kable(cbind(query[, c("code", "name_en")], ref[1:10, ], ref[11:20, ]),
      col.names = c("query code", "query name",
                    "ref code", "ref name", "ref code", "ref name"),
      caption = "The example lists")

## ----check----------------------------------------------------------------------------------------
messy <- data.frame(code = c("01", "02", "02", "03", "04"),
                    name_en = c("Rice", "Banana", "Plantain", "",
                                "Papaya, fresh/ ፓፓያ"),
                    name_local = "")
iss <- fm_check_input(messy, code = "code", name = "name_en",
                      name_local = "name_local")
kable(iss, row.names = FALSE, caption = "Issues returned by fm_check_input()")

## ----qc-------------------------------------------------------------------------------------------
chk <- list(
  fm_qc_check("code_two_names", "Codes that carry more than one name",
              messy[messy$code %in%
                      iss$code[iss$check == "code_multiple_names"], ],
              level = "review",
              action = "split the code into one item per name"),
  fm_qc_check("empty_name", "Rows with an empty English name",
              messy[messy$name_en == "", ], level = "stop",
              action = paste0("fill the name or drop the row in the ",
                              "preparation script")))
qc_file <- file.path(tempdir(), "example_qc.xlsx")
smry <- fm_write_qc(chk, qc_file)
kable(smry, row.names = FALSE,
      caption = "The summary sheet written by fm_write_qc()")

## ----registry-------------------------------------------------------------------------------------
reg <- file.path(tempdir(), "other_specify_registry.csv")
run1 <- fm_registry_ids(data.frame(key = c("banh mi", "che")), "key", reg,
                        prefix = "XX_OTH")
run2 <- fm_registry_ids(data.frame(key = c("xoi", "banh mi")), "key", reg,
                        prefix = "XX_OTH")
run2      # "banh mi" keeps XX_OTH001; "xoi" is new

## ----helpers--------------------------------------------------------------------------------------
# a name key for comparing names: lower case, punctuation and tags out,
# any script kept
fm_name_key(c("Rice, white (boiled)*", "ወተት"))

# edit-distance similarity and share of shared words between two names
fm_namesim(c("Condensed milk", "Banana"),
           c("Milk condensed sweetened", "Bananas"))

# for each name in one list, the most similar name in another list
# (e.g. a typed "other, specify" food -> the closest questionnaire item)
typed  <- data.frame(code = c("O1", "O2"),
                     name = c("Condensed milk", "Sticky rice cake"))
listed <- data.frame(code = c("A", "B", "C"),
                     name = c("Sweetened condensed milk", "Sticky rice",
                              "Cake"))
fm_nearest(typed, listed, code = "code", name = "name")

# records and units with a flag, by group (e.g. share of outlets with an
# "other" food, by module)
rec <- data.frame(group = c("Dairy", "Dairy", "Dairy", "Fruit", "Fruit"),
                  unit  = c("o1", "o2", "o2", "o1", "o3"),
                  flag  = c(1, 0, 1, 0, 0))
fm_flag_share(rec, "group", "unit", "flag",
              flag_label = "other", unit_label = "outlet")

## ----fig2, echo=FALSE, out.width="88%", fig.alt="One food name split by fm_facets() into identity, form facets (cooking, preservation, physical, processing) and other facets (part, maturity, fat, additive)"----
fig("pkg_fig2_facets.png")

## ----facets---------------------------------------------------------------------------------------
fq <- fm_facets(query, code = "code", name = "name_en", source = "query")
fr <- fm_facets(ref,   code = "code", name = "name_en", source = "reference")
kable(as.data.frame(fq)[, c("name", "identity", "cooking", "preservation",
                            "physical", "fat", "additive", "implied")],
      caption = "Facets of the query list")

## ----lexicon--------------------------------------------------------------------------------------
lx <- fm_lexicon()
lx
kable(head(lx$synonyms, 5), caption = "First rows of the synonym table")

## ----fig3, echo=FALSE, out.width="80%", fig.alt="Funnel of the matching hierarchy: reference rows in scope, candidate pool, identity gate, form ranking, other facets ranking, top-k candidates"----
fig("pkg_fig3_hierarchy.png")

## ----states---------------------------------------------------------------------------------------
st <- data.frame(query = c("boiled", "raw", "boiled", NA, NA),
                 reference = c("boiled", "fried", NA, "fried", NA))
st$state <- fm_compare_facets(st$query, st$reference)
st$`counts in form/other score as` <- c("1", "0", "0.5 (form gap)", "0.5",
                                        "left out")
kable(st, caption = "fm_compare_facets(): the five states")

## ----match----------------------------------------------------------------------------------------
m <- fm_match(fq, fr, identity_min = 0.35, k = 3)
m
cols <- c("query_name", "rank", "ref_name",
          "identity_score", "form_score", "other_score", "total", "form_gap")
kable(m$candidates[m$candidates$query_code %in%
                     c("D001", "D002", "D005", "D009"), cols],
      row.names = FALSE, caption = "Candidates for four query items")

## ----rescore--------------------------------------------------------------------------------------
alt <- fm_rerank(m$candidates,
                 weights = c(identity = 0.5, form = 0.4, other = 0.1),
                 sort = "weighted")
kable(alt[alt$query_code == "D002",
          c("query_name", "rank", "ref_name", "total")], row.names = FALSE,
      caption = paste0("Egg, hen, poached with weights 0.5 / 0.4 / 0.1 ",
                       "and the weighted sort"))

## ----noid-----------------------------------------------------------------------------------------
q2 <- rbind(query[, c("code", "name_en")],
            data.frame(code = "D011", name_en = "Quinoa, cooked"))
m2 <- fm_match(fm_facets(q2, code = "code", name = "name_en"), fr,
               identity_min = 0.35, k = 3)
m2$no_identity_match

## ----fig4, echo=FALSE, out.width="88%", fig.alt="Review loop: candidates, review workbook, reviewers, review QC after every round, next round for open rows, consolidation of all rounds into the decision log and the final decisions"----
fig("pkg_fig4_review_loop.png")

