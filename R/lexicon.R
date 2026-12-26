#' Load the matching lexicon (knowledge tables)
#'
#' The lexicon is a set of plain CSV tables, so domain knowledge can be
#' reviewed, edited and versioned without changing code:
#'
#' * `facet_terms.csv`: term -> facet (cooking, preservation, physical,
#'   maturity, fat, additive, part) and normalised value. `keep_in_identity`
#'   marks words that are also foods or parts in their own right ("flour",
#'   "bread", "leaf").
#' * `synonyms.csv`: variant -> canonical token. `context = "not_dairy"`
#'   applies the mapping only when no dairy word is present (cow -> beef,
#'   but "cow milk" stays as it is).
#' * `stopwords.csv`: words with no food identity.
#' * `qualifier_words.csv`: words that weakly signal identity: `category`
#'   (fruit, fish) or `dish` (curry, salad).
#' * `descriptor_map.csv` (optional): full descriptor values from extra
#'   columns such as Intake `tag1` / `tag2` -> facet and value. Facet
#'   `qualifier` means "parse this text as a bracketed qualifier"; facet
#'   `ignore` drops the value ("Another color", "Not red"). Values not in the
#'   table are parsed as bracketed qualifiers.
#' * `implied_facets.csv` (optional): rules that fill a facet the name does
#'   not state. A `trigger` row names a `word` or a food `group`: a word of
#'   the identity, or any word of that group, sets the value (group `meat`
#'   -> `processing = unprocessed`; groups `cereal` and `pulse` and seed
#'   words -> `physical = whole`) unless an `except` word for the same facet
#'   is present ("egg", "broth"). A stated value always wins. The same rules
#'   run on both lists.
#' * `food_groups.csv` (optional): food word -> food group (cereal, pulse,
#'   meat, fish, fruit, vegetable, dairy, ...). Most words are derived from
#'   the FAOSTAT item lists (FAO, CC BY 4.0; see `source`); the script is
#'   `data-raw/food_groups.R` in the package sources. The groups drive
#'   group rules in `implied_facets.csv` and the `food_group` column of
#'   [fm_facets()].
#'
#' Every table also has two provenance columns:
#' * `source`: where the entry comes from (a short reference with version or
#'   year). Most shipped entries are "foodmatchr authors, project
#'   experience (reviewed)"; a public citation replaces this when one is
#'   found. Most `food_groups` words cite the FAOSTAT item lists.
#' * `scope`: where the entry holds: `"global"`, or a region or ISO country
#'   code for an entry that only holds locally. For now `scope` is recorded
#'   only; all entries are used whatever their scope.
#'
#' Entries shipped with the package are general food vocabulary with a
#' source whose terms allow it. Names that come from a project's own food
#' lists (local names, dishes) belong in a project copy of the lexicon, not
#' in the package. Lexicon folders without `source` / `scope` (made with an
#' earlier version) are read as before: `source` is empty and `scope` is
#' `"global"`.
#'
#' @param dir Folder holding the CSV files. `NULL` (default) uses the tables
#'   shipped with the package. To customise, copy the shipped folder
#'   (`system.file("extdata", "lexicon", package = "foodmatchr")`), edit the
#'   files and point `dir` at your copy.
#'
#' @return A named list of data frames: `facet_terms`, `synonyms`,
#'   `stopwords`, `qualifier_words`, `descriptor_map`, `implied_facets`,
#'   `food_groups` (the last three are empty when their files are missing),
#'   each with the columns `source` and `scope`.
#' @seealso `vignette("lexicon", package = "foodmatchr")` for adding entries
#'   to a project copy and checking that they help.
#' @export
#' @examples
#' lex <- fm_lexicon()
#' head(lex$facet_terms)
fm_lexicon <- function(dir = NULL) {
  if (is.null(dir)) dir <- system.file("extdata", "lexicon",
                                       package = "foodmatchr")
  files <- c(facet_terms = "facet_terms.csv", synonyms = "synonyms.csv",
             stopwords = "stopwords.csv",
             qualifier_words = "qualifier_words.csv")
  paths <- file.path(dir, files)
  missing <- !file.exists(paths)
  if (any(missing)) {
    stop("Lexicon file(s) not found in '", dir, "': ",
         toString(files[missing]), call. = FALSE)
  }
  out <- lapply(paths, utils::read.csv, stringsAsFactors = FALSE,
                encoding = "UTF-8", na.strings = "")
  names(out) <- names(files)
  for (nm in names(.fm_lexicon_optional)) {
    pth <- file.path(dir, .fm_lexicon_optional[[nm]]$file)
    out[[nm]] <- if (file.exists(pth)) {
      utils::read.csv(pth, stringsAsFactors = FALSE, encoding = "UTF-8",
                      na.strings = "")
    } else .fm_lexicon_optional[[nm]]$empty
  }
  out <- lapply(out, .fm_lexicon_provenance)
  # implied-facet rules name a word or a food group (folders made before
  # version 0.0.0.9015 have no `group` column)
  if (!"group" %in% names(out$implied_facets))
    out$implied_facets$group <- rep(NA_character_, nrow(out$implied_facets))
  out$descriptor_map$key <- tolower(gsub("\\s+", " ",
                                         trimws(out$descriptor_map$descriptor)))
  out$facet_terms$term <- tolower(trimws(out$facet_terms$term))
  out$facet_terms$keep_in_identity <-
    as.logical(out$facet_terms$keep_in_identity)
  # longest terms first so "boiled drained" wins over "boiled"
  out$facet_terms <- out$facet_terms[order(-nchar(out$facet_terms$term)), ]
  out$synonyms$context[is.na(out$synonyms$context)] <- ""
  structure(out, class = c("fm_lexicon", "list"))
}

# optional tables: file name and the empty table used when the file is
# missing (older lexicon folders may not have them)
.fm_lexicon_optional <- list(
  descriptor_map = list(
    file = "descriptor_map.csv",
    empty = data.frame(descriptor = character(0), facet = character(0),
                       value = character(0), stringsAsFactors = FALSE)),
  implied_facets = list(
    file = "implied_facets.csv",
    empty = data.frame(word = character(0), facet = character(0),
                       value = character(0), role = character(0),
                       stringsAsFactors = FALSE)),
  food_groups = list(
    file = "food_groups.csv",
    empty = data.frame(word = character(0), group = character(0),
                       stringsAsFactors = FALSE)))

# provenance columns of a lexicon table: lexicon folders made before
# version 0.0.0.9013 have no `source` / `scope`; they get source NA and
# scope "global" (an empty scope also means "global")
.fm_lexicon_provenance <- function(t) {
  if (!"source" %in% names(t)) t$source <- rep(NA_character_, nrow(t))
  if (!"scope" %in% names(t)) t$scope <- rep("global", nrow(t))
  t$scope <- as.character(t$scope)
  t$scope[is.na(t$scope) | trimws(t$scope) == ""] <- "global"
  t
}

#' @export
print.fm_lexicon <- function(x, ...) {
  cat("<fm_lexicon>\n")
  cat("  facet terms :", nrow(x$facet_terms), "(",
      toString(unique(x$facet_terms$facet)), ")\n")
  cat("  synonyms    :", nrow(x$synonyms), "\n")
  cat("  stopwords   :", nrow(x$stopwords), "\n")
  cat("  qualifiers  :", nrow(x$qualifier_words), "\n")
  cat("  descriptors :", NROW(x$descriptor_map), "mapped values\n")
  cat("  implied     :", NROW(x$implied_facets), "rules\n")
  cat("  food groups :", NROW(x$food_groups), "words in",
      length(unique(x$food_groups$group)), "groups\n")
  invisible(x)
}
