#' Normalise food-name text
#'
#' Lower-cases, transliterates accents, removes annotations such as
#' `[Part 1: ...]`, percentages and punctuation, and squeezes blanks. Word
#' boundaries are kept: unlike the earlier fuzzy-matching preparation, spaces
#' are **not** removed.
#'
#' @param x Character vector of food names.
#' @return Character vector of cleaned names.
#' @export
#' @examples
#' fm_clean("Beef meat, lean, ca. 5% fat, boiled* (without salt), drained")
fm_clean <- function(x) {
  x <- iconv(as.character(x), to = "ASCII//TRANSLIT", sub = " ")
  x <- tolower(x)
  x <- gsub("\\[[^]]*\\]", " ", x)               # [Part 1: ...] annotations
  x <- gsub("[0-9]+(\\.[0-9]+)? ?%", " ", x)     # percentages
  x <- gsub("[*:;/+&,.()_-]", " ", x)
  x <- gsub("[^a-z ]", " ", x)
  gsub("\\s+", " ", trimws(x))
}

#' Break food names into facets
#'
#' Applies **the same parser and the same lexicon** to any food list: the
#' query (diet) list and the reference (Intake / EI) list are treated
#' identically, so their facets can be compared one by one.
#'
#' Facet columns (`NA` = not stated in the name):
#'
#' - `identity`: main-food tokens (commodity, species, variety);
#'   example `"beef meat"`. Words are made singular ("peaches" -> peach,
#'   "olives" -> olive, "leaves" -> leaf), and two neighbouring words that
#'   together are a word of the lexicon's `food_groups` table are joined
#'   ("Cow peas" -> cowpea, "Chick peas" -> chickpea) before synonyms are
#'   applied.
#' - `identity_qualifier`: identity tokens that appeared only in brackets;
#'   example `"fish"` from "Salmon (fish)".
#' - `part`: part of plant or animal; example `"leaf"`, `"yolk"`.
#' - `cooking`: cooking method; example `"boiled"`.
#' - `preservation`: preservation state; example `"dried"`, `"smoked"`.
#' - `physical`: physical form; example `"flour"`.
#' - `processing`: industrial processing: processed / unprocessed meat,
#'   refined / dehulled grain; example `"processed"`.
#' - `maturity`: ripeness; example `"ripe"`.
#' - `fat`: fat level; example `"low"`.
#' - `additive`: salt, sugar, fortification; example `"salt"`.
#' - `implied`: facets filled by a rule, not stated in the name (see below);
#'   example `"processing=unprocessed"`.
#' - `food_group`: food groups of the identity words, from the lexicon's
#'   `food_groups` table; example `"meat"`, or `"meat; cereal"` for
#'   "Chicken rice". Shown for reviewers; not used in scores.
#'
#' Several values in one facet are joined with `"|"` (for example
#' `"roasted|boiled"`).
#'
#' **Descriptor columns.** Reference lists often separate items that share a
#' name only through extra columns (Intake `tag1` / `tag2`: "Processed meat"
#' vs "Not processed meat (fresh meat)", "Ground or powdered" vs "Whole").
#' Values listed in the lexicon's `descriptor_map` set a facet directly.
#' Other values are parsed as a bracketed qualifier of the name, and negated
#' or placeholder values ("Not red", "Another color") are skipped.
#'
#' **Implied facets.** The diet side rarely says "unprocessed" or "whole
#' seeds". To keep the two sides balanced, `implied_facets` rules fill such
#' facets from identity words on **both** lists: a word of the food group
#' `meat` gives `processing = unprocessed` (or `processed` when the name says
#' cured, smoked, salted, dried, canned, fermented or pickled), and a word of
#' the groups `cereal` or `pulse`, or a seed word, gives `physical = whole`.
#' A rule names a food group or a single word; the groups come from the
#' lexicon's `food_groups` table. A stated value (in the name or a
#' descriptor) always wins. Filled values are listed in `implied`, so
#' reviewers can tell them from stated ones.
#'
#' @param data A data frame, or a character vector of names.
#' @param code,name Column names for the food code and the English name.
#'   Required when `data` is a data frame (there are no defaults); ignored
#'   when `data` is a character vector.
#' @param descriptors Optional names of extra descriptor columns that hold
#'   facet information outside the name, for example the Intake `tag1` /
#'   `tag2`. See "Descriptor columns" above.
#' @param lexicon An [fm_lexicon()] object.
#' @param source A label stored in the output (for example `"diet"` or
#'   `"reference"`).
#'
#' @return A data frame with one row per input row: `source`, `code`,
#'   `name`, `descriptor`, `name_clean` and the columns above. It has class
#'   `fm_facets` and the attribute `lexicon_id`, the record of the lexicon
#'   used (see [fm_lexicon()]); [fm_match()] warns when the two lists were
#'   read with different lexicons.
#' @export
#' @examples
#' fm_facets(c("Fish, Salmon, grilled", "Salmon (fish)",
#'             "Broad beans, whole, dried, roasted, boiled"))
fm_facets <- function(data, code, name, descriptors = NULL,
                      lexicon = fm_lexicon(), source = NA_character_) {
  if (is.character(data)) {
    data <- data.frame(code = as.character(seq_along(data)), name_en = data,
                       stringsAsFactors = FALSE)
    code <- "code"; name <- "name_en"
  } else if (missing(code) || missing(name)) {
    stop("`code` and `name` must be given when `data` is a data frame: ",
         "the names of its food-code and English-name columns.",
         call. = FALSE)
  }
  stopifnot(is.data.frame(data), code %in% names(data), name %in% names(data),
            all(descriptors %in% names(data)))
  raw <- as.character(data[[name]])
  desc <- .fm_descriptors(data, descriptors, lexicon)
  # unmapped descriptors are parsed as a bracketed qualifier: "Biscuit (Sweet)"
  to_parse <- ifelse(desc$qual == "", raw, paste0(raw, " (", desc$qual, ")"))
  # group rules ("meat -> unprocessed") become one rule per word of the group
  lex_p <- lexicon
  lex_p$implied_facets <- .fm_rule_words(lexicon$implied_facets,
                                         lexicon$food_groups)
  parsed <- Map(.fm_parse_one, to_parse, desc$facets,
                MoreArgs = list(lexicon = lex_p))
  pick <- function(p, f) if (length(p$facets[[f]]))
    paste(p$facets[[f]], collapse = "|") else NA_character_
  out <- data.frame(
    source = source,
    code = as.character(data[[code]]),
    name = raw,
    descriptor = ifelse(desc$text == "", NA_character_, desc$text),
    name_clean = fm_clean(raw),
    identity = vapply(parsed, function(p) paste(p$identity, collapse = " "),
                      ""),
    identity_qualifier = vapply(parsed, function(p)
      if (length(p$qualifier)) paste(p$qualifier, collapse = " ") else
        NA_character_, ""),
    stringsAsFactors = FALSE)
  for (f in .fm_facet_cols) out[[f]] <- vapply(parsed, pick, "", f = f)
  out$implied <- vapply(parsed, function(p)
    if (length(p$implied)) paste(p$implied, collapse = "; ") else
      NA_character_, "")
  out$food_group <- vapply(parsed, function(p)
    .fm_food_group(p$identity, lexicon$food_groups), "")
  out$identity[out$identity == ""] <- NA_character_
  rownames(out) <- NULL
  class(out) <- c("fm_facets", "data.frame")
  attr(out, "lexicon_id") <- attr(lexicon, "lexicon_id")
  out
}

# ---- internal helpers --------------------------------------------------------

# implied-facet rules with each group rule (`group` filled) replaced by one
# word rule per word of that group in the food-group table
.fm_rule_words <- function(imp, groups) {
  if (!NROW(imp) || is.null(imp$group)) return(imp)
  is_grp <- !is.na(imp$group) & imp$group != ""
  if (!any(is_grp)) return(imp)
  expand <- lapply(which(is_grp), function(i) {
    w <- if (NROW(groups)) groups$word[groups$group %in% imp$group[i]] else
      character(0)
    r <- imp[rep(i, length(w)), , drop = FALSE]
    r$word <- w
    r
  })
  out <- do.call(rbind, c(list(imp[!is_grp, , drop = FALSE]), expand))
  rownames(out) <- NULL
  out
}

# food groups of the identity words, in word order ("; "-joined), or NA
.fm_food_group <- function(tok, groups) {
  g <- if (NROW(groups)) groups$group[match(tok, groups$word)] else NULL
  g <- unique(g[!is.na(g)])
  if (length(g)) paste(g, collapse = "; ") else NA_character_
}

.fm_facet_cols <- c("part", "cooking", "preservation", "physical", "processing",
                    "maturity", "fat", "additive")

# preservation states that make a meat item "processed" (GDQS definition:
# preserved by smoking, curing, salting, drying, canning or adding
# preservatives)
.fm_processed_preservation <- c("cured", "smoked", "salted", "canned", "dried",
                                "fermented", "pickled")

# Read descriptor columns (e.g. Intake tag1 / tag2). Values listed in the
# lexicon's descriptor_map set a facet directly ("Processed meat" ->
# processing = processed; "Ground or powdered" -> physical = powder), become
# qualifier text, or are ignored. Values not in the map are kept as qualifier
# text, except empty / "NULL" / "0" and negations ("Not ...", "Another ...").
# Returns list(text = display text, qual = text to parse, facets = list per
# row).
.fm_descriptors <- function(data, descriptors, lexicon) {
  n <- nrow(data)
  text <- qual <- rep("", n); facets <- rep(list(list()), n)
  for (d in descriptors) {
    v <- trimws(as.character(data[[d]]))
    v[is.na(v) | v %in% c("", "NULL", "0")] <- ""
    key <- tolower(gsub("\\s+", " ", v))
    hit <- match(key, lexicon$descriptor_map$key)
    for (i in which(v != "")) {
      text[i] <- .fm_join(text[i], v[i])
      r <- .fm_descriptor_one(v[i], key[i], hit[i], lexicon$descriptor_map)
      if (!is.null(r$facet))
        facets[[i]][[r$facet]] <- unique(c(facets[[i]][[r$facet]], r$value))
      if (!is.null(r$qual)) qual[i] <- .fm_join(qual[i], r$qual)
    }
  }
  list(text = text, qual = qual, facets = facets)
}

# "a" and "b" joined with ", " (just "b" when "a" is empty)
.fm_join <- function(a, b) if (a == "") b else paste0(a, ", ", b)

# what one descriptor value gives: list(facet, value) for a mapped facet,
# list(qual) for qualifier text, or an empty list (ignored or a negation)
.fm_descriptor_one <- function(v, key, hit, dm) {
  if (is.na(hit)) {
    if (grepl("^(not|another|other)\\b", key, perl = TRUE)) return(list())
    return(list(qual = gsub("[()]", " ", v)))
  }
  f <- dm$facet[hit]
  if (f == "ignore") return(list())
  if (f == "qualifier") return(list(qual = dm$value[hit]))
  list(facet = f, value = dm$value[hit])
}

# Fill facets that the name does not state, from identity words
# (lexicon$implied_facets). `words` are all words of the name (stop words
# included, facet terms removed: "Beef fat" sees "fat", "medium fat" does not).
# Labels "facet=value" mark a default fill (no evidence in the text);
# "facet<-preservation" marks a value derived from a stated preservation word.
.fm_implied <- function(tok, facets, lexicon, words = tok) {
  imp <- lexicon$implied_facets
  lab <- character(0)
  if (!NROW(imp) || !length(tok)) return(list(facets = facets, implied = lab))
  all_w <- unique(c(tok, words))
  facets <- .fm_ground_meat(facets, imp, tok, all_w)
  for (f in unique(imp$facet)) {
    v <- .fm_implied_value(f, imp[imp$facet == f, ], facets, tok, all_w)
    if (is.null(v)) next
    facets[[f]] <- v[["value"]]
    lab <- c(lab, v[["label"]])
  }
  list(facets = facets, implied = lab)
}

# "ground" meat is minced meat, not a powder
.fm_ground_meat <- function(facets, imp, tok, all_w) {
  proc <- imp[imp$facet == "processing", ]
  is_meat <- any(proc$word[proc$role == "trigger"] %in% tok) &&
    !any(proc$word[proc$role == "except"] %in% all_w)
  if (is_meat && "powder" %in% facets$physical)
    facets$physical <- unique(sub("^powder$", "minced", facets$physical))
  facets
}

# implied value of facet f with its label, or NULL: no trigger word, an
# exception word, or a stated value (a stated value always wins)
.fm_implied_value <- function(f, rows, facets, tok, all_w) {
  trig <- rows[rows$role == "trigger" & rows$word %in% tok, ]
  if (!nrow(trig) || any(rows$word[rows$role == "except"] %in% all_w) ||
      length(facets[[f]])) return(NULL)
  if (f == "processing" &&
      any(facets$preservation %in% .fm_processed_preservation))
    return(c(value = "processed", label = "processing<-preservation"))
  c(value = trig$value[1], label = paste0(f, "=", trig$value[1]))
}


.fm_singular <- function(w) {
  irr <- match(w, names(.fm_plural_words))
  done <- !is.na(irr)
  w[done] <- .fm_plural_words[irr[done]]
  x <- w[!done]
  x <- sub("ies$", "y", x)
  x <- sub("(tomato|potato|mango)es$", "\\1", x)
  x <- sub("(ch|sh|x|ss)es$", "\\1", x)                 # peaches -> peach
  x <- sub("ves$", "ve", x)                             # olives -> olive
  w[!done] <- ifelse(nchar(x) > 3 & grepl("[^su]s$", x), sub("s$", "", x), x)
  w
}

# plurals the rules above would get wrong, and words that look plural but
# are not
.fm_plural_words <- c(
  leaves = "leaf", loaves = "loaf", halves = "half", calves = "calf",
  shelves = "shelf", knives = "knife", geese = "goose",
  quiches = "quiche", brioches = "brioche", ceviches = "ceviche",
  molasses = "molasses", species = "species")

# two neighbouring words that together are a food word of the lexicon's
# food-group table are joined: "cow pea" -> "cowpea", "chick pea" ->
# "chickpea". This runs before synonyms, so "cow" is not read as beef.
.fm_join_foods <- function(tok, groups) {
  if (length(tok) < 2 || !NROW(groups)) return(tok)
  out <- character(0)
  i <- 1L
  while (i <= length(tok)) {
    two <- if (i < length(tok)) paste0(tok[i], tok[i + 1L]) else NA
    if (!is.na(two) && two %in% groups$word) {
      out <- c(out, two)
      i <- i + 2L
    } else {
      out <- c(out, tok[i])
      i <- i + 1L
    }
  }
  out
}

# the words that .fm_join_foods() joins ("hemp", "seed" for "hempseed")
.fm_join_parts <- function(w, groups) {
  if (length(w) < 2 || !NROW(groups)) return(character(0))
  i <- which(paste0(w[-length(w)], w[-1]) %in% groups$word)
  unique(c(w[i], w[i + 1L]))
}

.fm_tokens <- function(s, lexicon) {
  stop_w <- lexicon$stopwords$word
  tok <- strsplit(trimws(s), " +")[[1]]
  tok <- tok[nchar(tok) > 1 & !tok %in% stop_w]
  if (!length(tok)) return(character(0))
  tok <- .fm_join_foods(.fm_singular(tok), lexicon$food_groups)
  syn <- lexicon$synonyms[lexicon$synonyms$context == "", ]
  hit <- match(tok, syn$variant)
  tok[!is.na(hit)] <- syn$canonical[hit[!is.na(hit)]]
  unique(tok[!tok %in% stop_w])
}


#' @export
print.fm_facets <- function(x, ...) {
  cat("<fm_facets>", nrow(x), "items")
  if (!all(is.na(x$source))) cat(" | source:", toString(unique(x$source)))
  cat("\n")
  print.data.frame(utils::head(x[, setdiff(names(x),
                                           c("source", "name_clean"))], 10),
                   right = FALSE, row.names = FALSE)
  if (nrow(x) > 10) cat("...", nrow(x) - 10, "more rows\n")
  invisible(x)
}

.fm_parse_one <- function(raw, extra = list(), lexicon) {
  if (is.na(raw)) return(list(identity = character(0), qualifier = character(0),
                              facets = list(), implied = character(0)))
  ft <- .fm_facet_terms(paste0(" ", fm_clean(raw), " "), lexicon)
  s <- ft$s
  facets <- .fm_stated_facets(ft$facets, extra)
  tok <- .fm_tokens(s, lexicon)
  facets <- .fm_dairy_whole(tok, facets)
  tok <- .fm_context_synonyms(tok, lexicon)
  # facets implied by identity words (meat -> unprocessed, seeds -> whole, ...);
  # the two words of a joined food word trigger too ("hemp seed" ->
  # "hempseed" keeps the rule of "seed")
  words <- .fm_singular(strsplit(trimws(s), " +")[[1]])
  imp <- .fm_implied(unique(c(tok, .fm_join_parts(words, lexicon$food_groups))),
                     facets, lexicon, words = words)
  list(identity = tok, qualifier = .fm_bracket_qualifiers(raw, tok, lexicon),
       facets = imp$facets, implied = imp$implied)
}

.fm_dairy_words <- c("milk", "cheese", "butter", "yogurt", "cream", "ghee",
                     "curd")

# facet terms found in the cleaned name s (" name "); terms not kept in the
# identity are removed from s
.fm_facet_terms <- function(s, lexicon) {
  facets <- list()
  ft <- lexicon$facet_terms
  for (i in seq_len(nrow(ft))) {
    pat <- paste0(" ", ft$term[i], " ")
    if (!grepl(pat, s, fixed = TRUE)) next
    f <- ft$facet[i]
    facets[[f]] <- unique(c(facets[[f]], ft$value[i]))
    if (!isTRUE(ft$keep_in_identity[i])) s <- gsub(pat, " ", s, fixed = TRUE)
  }
  list(s = s, facets = facets)
}

# add the facets set directly by descriptor columns (Intake tag1 / tag2);
# a raw food is a fresh food unless a preservation state is given
.fm_stated_facets <- function(facets, extra) {
  for (f in names(extra)) facets[[f]] <- unique(c(facets[[f]], extra[[f]]))
  if ("raw" %in% facets$cooking && is.null(facets$preservation))
    facets$preservation <- "fresh"
  facets
}

# dairy: "whole" means full fat, not a physical form
.fm_dairy_whole <- function(tok, facets) {
  if (!any(tok %in% .fm_dairy_words) || !"whole" %in% facets$physical ||
      !is.null(facets$fat)) return(facets)
  facets$fat <- "high"
  facets$physical <- setdiff(facets$physical, "whole")
  if (!length(facets$physical)) facets$physical <- NULL
  facets
}

# context-dependent synonyms (e.g. cow -> beef unless a dairy word is present)
.fm_context_synonyms <- function(tok, lexicon) {
  ctx <- lexicon$synonyms[lexicon$synonyms$context == "not_dairy", ]
  if (!nrow(ctx) || any(tok %in% .fm_dairy_words)) return(tok)
  hit <- match(tok, ctx$variant)
  tok[!is.na(hit)] <- ctx$canonical[hit[!is.na(hit)]]
  unique(tok)
}

# tokens that occur only inside brackets are qualifiers ("Salmon (fish)")
.fm_bracket_qualifiers <- function(raw, tok, lexicon) {
  paren <- regmatches(raw, gregexpr("\\(([^)]*)\\)", raw))[[1]]
  if (!length(paren)) return(character(0))
  outside <- .fm_tokens(fm_clean(gsub("\\([^)]*\\)", " ", raw)), lexicon)
  qual <- .fm_tokens(fm_clean(paste(paren, collapse = " ")), lexicon)
  setdiff(intersect(qual, tok), outside)
}
