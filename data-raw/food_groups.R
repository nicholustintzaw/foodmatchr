# =============================================================================
# data-raw/food_groups.R : the food-group table of the lexicon (#43)
#
# Derives inst/extdata/lexicon/food_groups.csv (food word -> group) from two
# FAOSTAT item lists, and adds the project words that FAO does not list.
# The FAO files are not part of the package. Download the bulk files of the
# FAOSTAT domains QCL (Production: Crops and livestock products) and FBS
# (Food Balances 2010-) from https://www.fao.org/faostat/en/#data, unzip the
# item-code lists and run from the package root:
#   Rscript data-raw/food_groups.R <folder with the two *_ItemCodes.csv>
#     [<file for the derivation table>]
# INPUT   Production_Crops_Livestock_E_ItemCodes.csv  (Item Code, CPC Code,
#                                                       Item)
#         FoodBalanceSheets_E_ItemCodes.csv           (Item Code, FBS Code,
#                                                       Item)
# OUTPUT  inst/extdata/lexicon/food_groups.csv
#         optional: one row per FAO item with its words and what was kept
#
# How a word gets its group:
# 1. Each FAO item name is read with fm_facets() and the shipped lexicon, so
#    every word is in the form the parser gives (lower case, singular,
#    synonyms applied: "Groundnuts" -> peanut, "Sheep" -> lamb).
# 2. The group comes from the item's CPC code (`cpc_groups` below); fish
#    groups come from the food-balance items S2761-S2769.
# 3. Words that name no food (forms, parts, "other", fibre crops) are left
#    out (`drop_words`). A word found in two groups takes the group in
#    `resolve`, or is left out.
# 4. Project words (implied-facet trigger words of earlier versions that FAO
#    does not list) are added with their project source.
# =============================================================================
suppressPackageStartupMessages(
  library(foodmatchr) # nolint: library_require_linter. standalone script
)
args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("Give the folder with the FAOSTAT item-code lists.")
in_dir <- args[1]

fao_src <- c(
  qcl = paste("FAO. 2025. FAOSTAT: Production: Crops and livestock products",
              "(item list). Accessed 26 December 2026. Licence: CC-BY-4.0"),
  fbs = paste("FAO. 2026. FAOSTAT: Food Balances (2010-) (item list).",
              "Accessed 26 December 2026. Licence: CC-BY-4.0"))
proj_src <- "foodmatchr authors, project experience (reviewed)"

# CPC code prefix -> group (longest prefix wins); prefixes not listed are
# not food (fibre, forage, tobacco, rubber, hides, wool) and are skipped
cpc_groups <- c(
  "011" = "cereal", "012" = "vegetable", "013" = "fruit", "0137" = "nut",
  "014" = "oilseed", "015" = "root_tuber", "0161" = "stimulant",
  "0162" = "stimulant", "0163" = "stimulant", "0164" = "stimulant",
  "0165" = "spice", "017" = "pulse", "0181" = "sugar_crop",
  "021" = "meat", "022" = "dairy", "023" = "egg", "02910" = "sugar",
  "211" = "meat", "2151" = "oil_fat", "2152" = "oil_fat",
  "216" = "oil_fat", "217" = "oil_fat", "221" = "dairy", "222" = "dairy",
  "235" = "sugar", "2391" = "stimulant", "242" = "beverage",
  "243" = "beverage")

drop_words <- c(
  # forms, states and parts
  "green", "dry", "excluding", "dehydrated", "shell", "shelled", "chilled",
  "bone", "rendered", "unrendered", "crude", "condensed", "evaporated",
  "powder", "skim", "malted", "natural", "leaf", "root", "tree", "flower",
  "stem", "cone", "kernel", "edible", "cooking",
  # generic or not a food word
  "other", "spp", "piper", "pimenta", "tropical", "genus", "vaccinium",
  "pome", "stone", "sour", "wild", "high", "starch", "inulin", "content",
  "aromatic", "crop", "seed", "oil", "broad", "string", "chick", "locust",
  "horse", "pigeon", "mammal", "game", "equine", "bird", "hen", "cow",
  "kid", "centrifugal", "cane", "beet", "black", "partly", "immediate",
  "packing", "exceeding", "kg", "chilly", "pepper", "camelid", "hop",
  "aquatic", "marine", "demersal", "pelagic", "freshwater", "diadromous",
  "animal", "bee", "cattle", "sweet", "tuber", "canary", "cotton", "rape",
  "alliaceous",
  # non-food oil crops
  "castor", "tung", "jojoba", "kapok", "kapokseed", "tallowtree",
  # group names that would set a facet for any dish ("breakfast cereal")
  "cereal", "pulse",
  # parser artefacts of plural names (fm_facets() reads "Olives" as "olif");
  # the natural word is added in `extra` below
  "olif", "clof", "peache", "vetche", "asse", "molasse", "geese",
  # "Cow peas" is read as "beef pea" (cow -> beef); cowpea is added below
  "beef_pea")

# word in two groups -> group kept
resolve <- c(bean = "pulse", pea = "pulse", maize = "cereal",
             chicory = "vegetable", berry = "fruit", beef = "meat",
             lamb = "meat", goat = "meat", buffalo = "meat",
             camel = "meat", pork = "meat", milk = "dairy",
             sesame = "oilseed", linseed = "oilseed", palm = "oilseed",
             peanut = "oilseed", soy = "oilseed", coconut = "oilseed",
             olive = "oilseed", rapeseed = "oilseed", cottonseed = "oilseed",
             sunflower = "oilseed", safflower = "oilseed", tea = "stimulant",
             barley = "cereal", cassava = "root_tuber", fruit = "fruit",
             meat = "meat", nut = "nut")

# natural forms of names the parser splits or changes (see drop_words)
extra <- data.frame(
  word = c("olive", "clove", "peach", "vetch", "molasses", "goose",
           "cowpea"),
  group = c("oilseed", "spice", "fruit", "pulse", "sugar", "meat", "pulse"),
  fao_item = c("Olives", "Cloves (whole stems); raw",
               "Peaches and nectarines", "Vetches", "Molasses", "Geese",
               "Cow peas; dry"),
  src = c("qcl", "qcl", "qcl", "qcl", "qcl", "qcl", "qcl"))

read_items <- function(f, code_col) {
  x <- utils::read.csv(file.path(in_dir, f), colClasses = "character",
                       check.names = FALSE)
  data.frame(code = sub("^'", "", x[[code_col]]), item = x$Item)
}
cpc_group <- function(code) {
  vapply(code, function(cd) {
    hit <- names(cpc_groups)[startsWith(cd, names(cpc_groups))]
    if (length(hit)) cpc_groups[[hit[which.max(nchar(hit))]]] else
      NA_character_
  }, "")
}

qcl <- read_items("Production_Crops_Livestock_E_ItemCodes.csv", "CPC Code")
qcl <- qcl[grepl("^[0-9]", qcl$code), ]
qcl$group <- cpc_group(qcl$code)
qcl$src <- "qcl"
fbs <- read_items("FoodBalanceSheets_E_ItemCodes.csv", "FBS Code")
fbs <- fbs[fbs$code %in% paste0("S", 2761:2769), ]
fbs$group <- "fish"
fbs$src <- "fbs"
items <- rbind(qcl, fbs)

fc <- fm_facets(items, code = "code", name = "item")
items$identity <- fc$identity
long <- do.call(rbind, lapply(seq_len(nrow(items)), function(i) {
  w <- if (is.na(items$identity[i])) character(0) else
    strsplit(items$identity[i], " ", fixed = TRUE)[[1]]
  if (identical(items$identity[i], "beef pea")) w <- "beef_pea"
  if (!length(w) || is.na(items$group[i])) return(NULL)
  data.frame(word = w, group = items$group[i], fao_item = items$item[i],
             src = items$src[i])
}))
long <- long[!long$word %in% drop_words, ]
long <- rbind(long, extra)

# one group per word
grp <- tapply(long$group, long$word, function(g) paste(sort(unique(g)),
                                                       collapse = "|"))
multi <- grepl("|", grp, fixed = TRUE)
unresolved <- names(grp)[multi & !names(grp) %in% names(resolve)]
if (length(unresolved))
  stop("Words in two groups without a rule: ", toString(unresolved))
grp[multi] <- resolve[names(grp)[multi]]
first_item <- long[!duplicated(long$word), ]
fao <- data.frame(word = names(grp), group = unname(grp),
                  source = fao_src[first_item$src[match(names(grp),
                                                         first_item$word)]],
                  scope = "global")

# project words: implied-facet trigger words of version 0.0.0.9014 that FAO
# does not list (offal words, frog, dog, ...), with their project group
proj <- data.frame(
  word = c("veal", "quail", "pigeon", "horse", "venison", "frog", "dog", "meat",
           "offal", "giblet", "liver", "kidney", "intestine", "hog", "maw",
           "stomach", "tripe", "tongue", "heart", "oxtail",
           "grain", "chickpea", "lentil"),
  group = c(rep("meat", 20), "cereal", "pulse", "pulse"))
proj <- proj[!proj$word %in% fao$word, ]
proj$source <- proj_src
proj$scope <- "global"

out <- rbind(fao, proj)
out <- out[order(out$group, out$word), ]
# same layout as the other lexicon files: only `source` is quoted
body <- utils::capture.output(utils::write.table(
  out, sep = ",", quote = 3, row.names = FALSE, col.names = FALSE, na = ""))
con <- file(file.path("inst", "extdata", "lexicon", "food_groups.csv"), "wb")
writeLines(c(paste(names(out), collapse = ","), body), con)  # LF endings
close(con)
cat("food_groups.csv:", nrow(out), "words,", length(unique(out$group)),
    "groups\n")
print(table(out$group))

if (length(args) > 1) {
  items$kept <- vapply(items$identity, function(id) {
    w <- if (is.na(id)) character(0) else strsplit(id, " ", fixed = TRUE)[[1]]
    paste(intersect(w, out$word), collapse = " ")
  }, "")
  utils::write.csv(items, args[2], row.names = FALSE, na = "")
}
