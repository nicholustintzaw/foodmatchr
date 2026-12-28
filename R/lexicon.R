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
#' * `scope`: where the entry holds: `"global"` (everywhere), or the
#'   three-letter ISO 3166-1 alpha-3 code of the one country where it holds
#'   (`"VNM"`, `"ETH"`). An empty scope means `"global"`.
#'
#' @section Scope:
#' By default only the `"global"` rows are used. Rows tagged with a country
#' are used only when that country is named in `scope`, so a local name from
#' one country never reaches a match in another by accident. The global rows
#' are always used. `scope` takes several codes, which lets you borrow the
#' rows of a neighbouring country as a proxy: a Lao list with Thai rows is
#' `scope = c("LAO", "THA")`. A message tells you how many country rows were
#' left out. The shipped tables have global rows only; country rows come from
#' a project copy (see `vignette("lexicon", package = "foodmatchr")`).
#'
#' @section Lexicon record:
#' Each lexicon carries a short record, `"name | scope | fingerprint"`, for
#' example `"shipped 0.0.0.9016 | scope: global | 1a2b3c4d"` or
#' `"project copy: my_lexicon | scope: global, VNM | 5e6f7a8b"`. The name is
#' the package version or the folder name (never the full path). The
#' fingerprint is a checksum of the CSV contents, so two copies with the same
#' folder name but different entries can be told apart. [fm_facets()] and
#' [fm_match()] keep this record, the review workbook shows it in its
#' `settings` sheet and [fm_review_import()] writes it to the decision log
#' (column `lexicon`). Get it with `attr(lex, "lexicon_id")`.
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
#' @param scope `NULL` (default) for the global rows only, or one or more
#'   three-letter country codes (ISO 3166-1 alpha-3, for example `"VNM"` or
#'   `c("LAO", "THA")`) whose rows are used as well as the global rows.
#'
#' @return A named list of data frames: `facet_terms`, `synonyms`,
#'   `stopwords`, `qualifier_words`, `descriptor_map`, `implied_facets`,
#'   `food_groups` (the last three are empty when their files are missing),
#'   each with the columns `source` and `scope`, holding only the rows in
#'   scope. Attributes: `lexicon_id` (the record above) and `scopes` (rows
#'   per scope in the folder, used or not).
#' @seealso [fm_lexicon_scopes()] for the scopes of a lexicon and country
#'   codes; `vignette("lexicon", package = "foodmatchr")` for adding entries
#'   to a project copy and checking that they help.
#' @export
#' @examples
#' lex <- fm_lexicon()
#' head(lex$facet_terms)
#' attr(lex, "lexicon_id")
#' # global rows plus the rows of two countries (none in the shipped tables)
#' fm_lexicon(scope = c("LAO", "THA"))
fm_lexicon <- function(dir = NULL, scope = NULL) {
  scope <- .fm_scope_arg(scope)
  shipped <- system.file("extdata", "lexicon", package = "foodmatchr")
  if (is.null(dir)) dir <- shipped
  out <- .fm_lexicon_read(dir)
  scopes <- .fm_scope_counts(out)
  out <- .fm_lexicon_in_scope(out, scope, scopes)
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
  structure(out, class = c("fm_lexicon", "list"), scopes = scopes,
            lexicon_id = .fm_lexicon_id(dir, shipped, scope))
}

# all tables of a lexicon folder, every row, with the provenance columns
.fm_lexicon_read <- function(dir) {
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
  lapply(out, .fm_lexicon_provenance)
}

#' Scopes available in a lexicon
#'
#' Lists the scopes of a lexicon folder and how many rows each has, so you
#' can see which countries have their own entries before choosing `scope` in
#' [fm_lexicon()].
#'
#' @section What a scope is:
#' Every lexicon row has a `scope`:
#' * `"global"`: the entry holds everywhere. Global rows are **always** used.
#' * a **three-letter country code** (ISO 3166-1 alpha-3): the entry holds
#'   only in that country. These rows are used only when the country is
#'   named, for example `fm_lexicon(scope = "VNM")`. Several codes can be
#'   named, to borrow a neighbouring country's rows as a proxy:
#'   `fm_lexicon(scope = c("LAO", "THA"))` for a list from Laos.
#'
#' The lexicon shipped with the package has global rows only. Country rows
#' come from a project copy of the lexicon (see
#' `vignette("lexicon", package = "foodmatchr")`).
#'
#' @section Finding a country's code:
#' The codes are the ISO 3166-1 alpha-3 codes, also used by the United
#' Nations (M49 standard), the World Bank and most survey programmes. Some
#' examples:
#'
#' | Code | Country |
#' |---|---|
#' | BGD | Bangladesh |
#' | ETH | Ethiopia |
#' | GHA | Ghana |
#' | IND | India |
#' | KEN | Kenya |
#' | KHM | Cambodia |
#' | LAO | Lao People's Democratic Republic |
#' | MMR | Myanmar |
#' | MOZ | Mozambique |
#' | MWI | Malawi |
#' | NGA | Nigeria |
#' | NPL | Nepal |
#' | PAK | Pakistan |
#' | THA | Thailand |
#' | TZA | United Republic of Tanzania |
#' | VNM | Viet Nam |
#'
#' The full list is in the UN Statistics Division's M49 table
#' (<https://unstats.un.org/unsd/methodology/m49/>, column
#' "ISO-alpha3 Code") and on the ISO Online Browsing Platform
#' (<https://www.iso.org/obp/ui/#search>). foodmatchr checks that a code has
#' three letters, not that it is an existing country, so check the spelling.
#'
#' @param dir Folder holding the lexicon CSV files; `NULL` (default) for the
#'   tables shipped with the package.
#' @return A data frame with one row per scope, global first:
#'   * `scope`: `"global"` or the country code;
#'   * `rows`: number of rows with that scope, over all tables;
#'   * `tables`: the tables holding them, with their row counts;
#'   * `used`: `"always"` for global, `"when named in scope"` for a
#'     three-letter code, and `"never: not a three-letter code"` for any
#'     other value (fix it in the CSV file).
#' @seealso [fm_lexicon()] to load a lexicon with a scope.
#' @export
#' @examples
#' fm_lexicon_scopes()
#'
#' # a project copy with one Indian synonym
#' my_lex <- file.path(tempdir(), "my_lexicon_scopes")
#' dir.create(my_lex, showWarnings = FALSE)
#' invisible(file.copy(list.files(system.file("extdata", "lexicon",
#'                                            package = "foodmatchr"),
#'                                full.names = TRUE), my_lex))
#' cat("bhindi,okra,,example list 2026,IND\n",
#'     file = file.path(my_lex, "synonyms.csv"), append = TRUE)
#' fm_lexicon_scopes(my_lex)
fm_lexicon_scopes <- function(dir = NULL) {
  if (is.null(dir)) dir <- system.file("extdata", "lexicon",
                                       package = "foodmatchr")
  tabs <- .fm_lexicon_read(dir)
  n <- .fm_scope_counts(tabs)
  where <- vapply(names(n), function(s) {
    k <- vapply(tabs, function(t) sum(t$scope == s), 1L)
    toString(paste0(names(k)[k > 0], " (", k[k > 0], ")"))
  }, "")
  used <- rep("never: not a three-letter code", length(n))
  used[grepl("^[A-Z]{3}$", names(n))] <- "when named in scope"
  used[names(n) == "global"] <- "always"
  data.frame(scope = names(n), rows = unname(n), tables = unname(where),
             used = used, stringsAsFactors = FALSE)
}

# ---- scope and lexicon record ------------------------------------------------

# the `scope` argument: NULL or three-letter codes, upper case, sorted
.fm_scope_arg <- function(scope) {
  if (is.null(scope)) return(character(0))
  raw <- trimws(as.character(scope))
  bad <- !grepl("^[A-Za-z]{3}$", raw)
  if (any(bad))
    stop("`scope` takes three-letter country codes (ISO 3166-1 alpha-3, ",
         "for example \"VNM\"); not: ", toString(unique(raw[bad])),
         ". Global rows are always used.", call. = FALSE)
  sort(unique(toupper(raw)))
}

# rows per scope over all tables, global first
.fm_scope_counts <- function(out) {
  s <- unlist(lapply(out, `[[`, "scope"), use.names = FALSE)
  n <- table(s)
  n <- stats::setNames(as.integer(n), names(n))
  n[order(names(n) != "global", names(n))]
}

# keep the global rows and the rows of the countries in `scope`; a message
# names the country rows left out and the countries asked for but not found
.fm_lexicon_in_scope <- function(out, scope, scopes) {
  out <- lapply(out, function(t)
    t[t$scope %in% c("global", scope), , drop = FALSE])
  left <- scopes[!names(scopes) %in% c("global", scope)]
  if (length(left))
    message("fm_lexicon(): ", sum(left), " country rows not used (",
            paste0(names(left), ": ", left, collapse = ", "),
            "). Add their codes to `scope` to use them; see ",
            "fm_lexicon_scopes().")
  odd <- names(left)[!grepl("^[A-Z]{3}$", names(left))]
  if (length(odd))
    message("fm_lexicon(): scope values that are not three-letter country ",
            "codes (", toString(odd), ") are never used; write them as ",
            "ISO 3166-1 alpha-3 codes, for example \"IND\".")
  none <- setdiff(scope, names(scopes))
  if (length(none))
    message("fm_lexicon(): no rows for ", toString(none),
            "; only the global rows are used for ",
            if (length(none) > 1) "them." else "it.")
  out
}

# "name | scope | fingerprint" of a lexicon folder
.fm_lexicon_id <- function(dir, shipped, scope) {
  is_shipped <- nzchar(shipped) &&
    normalizePath(dir, mustWork = FALSE) ==
      normalizePath(shipped, mustWork = FALSE)
  name <- if (is_shipped)
    paste("shipped", as.character(utils::packageVersion("foodmatchr"))) else
      paste("project copy:", basename(normalizePath(dir, mustWork = FALSE)))
  paste0(name, " | scope: ", toString(c("global", scope)),
         " | ", .fm_lexicon_fingerprint(dir))
}

# checksum (8 characters) of the CSV contents of a lexicon folder; lines are
# read as text, so Windows and Unix line endings give the same value
.fm_lexicon_fingerprint <- function(dir) {
  f <- sort(list.files(dir, pattern = "\\.csv$"))
  txt <- unlist(lapply(f, function(x)
    c(x, readLines(file.path(dir, x), warn = FALSE, encoding = "UTF-8"))))
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines(txt, tmp, useBytes = TRUE)
  substr(unname(tools::md5sum(tmp)), 1, 8)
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
  s <- trimws(as.character(t$scope))
  s[is.na(s) | s == "" | tolower(s) == "global"] <- "global"
  # country codes in upper case ("vnm" -> "VNM")
  s[s != "global"] <- toupper(s[s != "global"])
  t$scope <- s
  t
}

#' @export
print.fm_lexicon <- function(x, ...) {
  cat("<fm_lexicon>\n")
  cat("  lexicon     :", attr(x, "lexicon_id"), "\n")
  sc <- attr(x, "scopes")
  if (length(sc))
    cat("  rows by scope (in folder):",
        paste0(names(sc), " (", sc, ")", collapse = ", "), "\n")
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
