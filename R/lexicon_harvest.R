#' Harvest candidate lexicon entries from review decisions
#'
#' Reads reviewed decisions and lists the words that could become lexicon
#' entries, so that what reviewers decided by hand in one round or one
#' country helps the matcher in the next. Nothing is written to a lexicon: the
#' result is a list of suggestions for a person to keep or drop. Test the kept
#' entries with [fm_lexicon_evaluate()] before using them.
#'
#' Three types of row are returned:
#'
#' * `synonym`: a decided pair (match code in `codes`) whose identities differ
#'   by one word on each side, for example "Bhindi, boiled" decided as "Okra,
#'   boiled" gives `bhindi -> okra`. Suggested table: `synonyms`.
#' * `multi_word`: a decided pair whose identities differ by more than one
#'   word ("Arhar dal" vs "Pigeon pea"). A synonym maps one word to one word,
#'   so these are decided by hand.
#' * `unknown_word`: a word of a decided query name that no reference
#'   identity has (a local food name, a word without identity, a form word).
#'   Words already listed in a synonym or multi-word row are not repeated.
#'   Items left unmatched (code 9) are included, since their words often
#'   explain why.
#'
#' The `note` column flags rows to look at closely:
#'
#' * **CAUTION**: the word is itself a food word of the reference list.
#'   Mapping it to another word makes those reference items look the same
#'   ("saag" -> spinach makes a reference "Saag" item look like spinach).
#' * **CONFLICT**: the same word is proposed with more than one meaning.
#' * **Already a synonym**: the word is in the lexicon already (for example
#'   as a row of another scope).
#'
#' An entry that holds in one country may be wrong in another. Give such rows
#' the country's three-letter code in `scope` (see [fm_lexicon_scopes()]).
#'
#' @param decisions Reviewed decisions: a decision log from
#'   [fm_review_import()] or [fm_review_consolidate()] (data frame or CSV
#'   path), or its current decisions ([fm_current_decisions()]). Needs the
#'   columns `query_code`, `query_name`, `ref_code`, `ref_name` and
#'   `match_code`. With a log, only each item's latest decision is used.
#' @param ref The reference list as read by [fm_facets()], with the same
#'   lexicon as `lexicon`.
#' @param lexicon An [fm_lexicon()] object: the lexicon used for matching.
#' @param codes Match codes whose pairs give `synonym` and `multi_word` rows.
#'   Default codes 1 and 2 (the identity was matched; see [fm_match_codes()]).
#'   Proxy matches (code 4) are left out on purpose: the foods differ.
#' @param n_examples Number of example food names per row.
#' @param file Optional path of an `.xlsx` file to write the rows to, with an
#'   instructions sheet (needs the package openxlsx).
#' @param overwrite Overwrite `file` if it exists.
#'
#' @return A data frame, one row per suggested entry: `type`, `word`,
#'   `canonical`, `table` (suggested lexicon table; empty when a person must
#'   decide), `n_items` (decided items with the word), `match_codes`,
#'   `examples`, `note`, and the empty columns `keep`, `source` and `scope`
#'   for the reviewer. The attribute `lexicon_id` records the lexicon used.
#'   With no suggestions the data frame has no rows. Returned invisibly when
#'   `file` is given.
#' @seealso [fm_lexicon_evaluate()] to test kept entries;
#'   `vignette("lexicon", package = "foodmatchr")`.
#' @examples
#' ref <- data.frame(code = paste0("R", 1:4),
#'                   name = c("Okra, boiled", "Fenugreek leaves, raw",
#'                            "Rice, boiled", "Spinach, boiled"))
#' rf <- fm_facets(ref, code = "code", name = "name")
#' dec <- data.frame(
#'   query_code = c("A1", "A2", "A3"),
#'   query_name = c("Bhindi, boiled", "Methi leaves, raw", "Kachu, boiled"),
#'   ref_code = c("R1", "R2", NA),
#'   ref_name = c("Okra, boiled", "Fenugreek leaves, raw", NA),
#'   match_code = c(1, 1, 9))
#' fm_lexicon_harvest(dec, rf)[, c("type", "word", "canonical", "n_items")]
#' @export
fm_lexicon_harvest <- function(decisions, ref, lexicon = fm_lexicon(),
                               codes = c(1, 2), n_examples = 3,
                               file = NULL, overwrite = FALSE) {
  stopifnot(inherits(ref, "fm_facets"), is.numeric(codes),
            n_examples >= 1)
  .fm_lexicon_same(ref, lexicon, "fm_lexicon_harvest()")
  d <- .fm_harvest_decisions(decisions)
  qw <- .fm_words(.fm_identity_of(d$query_name, lexicon))
  rw <- .fm_harvest_ref_words(d, ref, lexicon)
  vocab <- unique(unlist(.fm_words(ref$identity)))

  pairs <- .fm_harvest_pairs(d, qw, rw, codes)
  seen <- unlist(strsplit(pairs$word, " ", fixed = TRUE))
  long <- rbind(pairs, .fm_harvest_unknown(d, qw, c(vocab, seen)))
  out <- .fm_harvest_notes(.fm_harvest_collapse(long, n_examples), lexicon,
                           vocab)
  attr(out, "lexicon_id") <- attr(lexicon, "lexicon_id")
  if (is.null(file)) return(out)
  .fm_lexicon_xlsx(list(instructions = .fm_harvest_instructions(),
                        harvest = out), file, overwrite)
  invisible(out)
}

#' Test lexicon entries on a list whose matches are known
#'
#' Matches one list twice, with the `current` lexicon and with a `new` one
#' (for example a project copy with harvested entries added), and compares
#' the top candidate of each item with its reviewed answer. Use a list that
#' was **not** used to find the entries (another country, another round), so
#' the test shows whether the entries hold beyond the list they came from.
#'
#' The answer for an item is the reference item(s) it was decided as, with a
#' match code in `codes`. Each item gets a status:
#'
#' * `GAINED`: the top candidate is wrong with `current` and correct with
#'   `new`.
#' * `LOST`: correct with `current`, wrong with `new`.
#' * `NEW WRONG CANDIDATE`: no candidate with `current`, a wrong one with
#'   `new`.
#' * `correct in both`, `wrong in both`.
#'
#' The verdict is **REVIEW FIRST** when any item is lost or has a new wrong
#' candidate (find the entries that cause them; a wrong candidate that looks
#' plausible is easy to miss in review), **ADOPT** when items are gained and
#' none lost, and **NO CHANGE** otherwise.
#'
#' @param query,ref Data frames: the test list and the reference list.
#' @param query_code,query_name,ref_code,ref_name Code and name columns.
#' @param decisions Reviewed decisions of the test list (see
#'   [fm_lexicon_harvest()]): they give the answers.
#' @param current,new Two [fm_lexicon()] objects.
#' @param identity_min Required. Passed to [fm_match()].
#' @param codes Match codes that count as an answer (default 1 and 2).
#' @param k Number of candidates kept per item; the result also says whether
#'   the answer is among them.
#' @param file Optional path of an `.xlsx` file for the report (needs the
#'   package openxlsx).
#' @param overwrite Overwrite `file` if it exists.
#' @param ... Further settings passed to [fm_match()].
#'
#' @return An object of class `fm_lexicon_evaluation`, a list with
#'   `summary` (counts per lexicon), `items` (one row per item with an
#'   answer: the answer, the top candidate and whether it is correct with each
#'   lexicon, and the status, problems first), `verdict` (one sentence) and
#'   `settings` (the lexicon records and matching settings). Printing it shows
#'   the counts, the verdict and the items that changed.
#' @seealso [fm_lexicon_harvest()].
#' @examples
#' query <- data.frame(code = c("B1", "B2", "B3"),
#'                     name = c("Bhindi, fried", "Saag, boiled",
#'                              "Rice, boiled"))
#' ref <- data.frame(code = paste0("R", 1:4),
#'                   name = c("Okra, fried", "Saag, boiled",
#'                            "Spinach, boiled", "Rice, boiled"))
#' dec <- data.frame(query_code = c("B1", "B2", "B3"),
#'                   query_name = query$name,
#'                   ref_code = c("R1", "R2", "R4"),
#'                   ref_name = c("Okra, fried", "Saag, boiled",
#'                                "Rice, boiled"),
#'                   match_code = 1)
#' # a project copy with two harvested synonyms
#' my_lex <- file.path(tempdir(), "lexicon_eval_example")
#' dir.create(my_lex, showWarnings = FALSE)
#' invisible(file.copy(list.files(system.file("extdata", "lexicon",
#'                                            package = "foodmatchr"),
#'                                full.names = TRUE), my_lex,
#'                     overwrite = TRUE))
#' cat("bhindi,okra,,example,global\nsaag,spinach,,example,global\n",
#'     file = file.path(my_lex, "synonyms.csv"), append = TRUE)
#' ev <- fm_lexicon_evaluate(query, ref, "code", "name", "code", "name",
#'                           decisions = dec, current = fm_lexicon(),
#'                           new = fm_lexicon(my_lex), identity_min = 0.3)
#' ev
#' @export
fm_lexicon_evaluate <- function(query, ref, query_code, query_name, ref_code,
                                ref_name, decisions, current, new,
                                identity_min, codes = c(1, 2), k = 5,
                                file = NULL, overwrite = FALSE, ...) {
  if (missing(identity_min)) stop("`identity_min` must be set by the user.",
                                  call. = FALSE)
  stopifnot(inherits(current, "fm_lexicon"), inherits(new, "fm_lexicon"))
  key <- .fm_eval_answers(decisions, query[[query_code]], codes)
  items <- data.frame(query_code = names(key),
                      query_name = query[[query_name]][
                        match(names(key), query[[query_code]])],
                      answer = vapply(key, toString, ""),
                      stringsAsFactors = FALSE)
  lists <- list(query = query, ref = ref, cols = c(query_code, query_name,
                                                   ref_code, ref_name))
  lexicons <- list(current = current, new = new)
  for (nm in names(lexicons)) {
    m <- .fm_eval_match(lists, lexicons[[nm]], identity_min, k, ...)
    items <- cbind(items, .fm_eval_side(items$query_code, m, key, k, nm))
  }
  items$status <- .fm_eval_status(items)
  items <- items[order(match(items$status, .fm_eval_levels)), ]
  rownames(items) <- NULL
  out <- .fm_eval_result(items, k, codes, current, new, identity_min)
  if (!is.null(file)) .fm_lexicon_xlsx(list(summary = out$summary,
                                            items = out$items), file,
                                       overwrite, status = TRUE)
  out
}

#' @export
print.fm_lexicon_evaluation <- function(x, ...) {
  s <- x$settings
  cat("<fm_lexicon_evaluation>\n")
  cat("  current lexicon   :", s$current, "\n")
  cat("  new lexicon       :", s$new, "\n")
  tab <- table(factor(x$items$status, .fm_eval_levels))
  for (i in names(tab)) cat(sprintf("  %-18s: %d\n", i, tab[[i]]))
  cat("\n ", x$verdict, "\n")
  ch <- x$items[!x$items$status %in% c("correct in both", "wrong in both"),
                c("query_name", "answer", "top1_current", "top1_new",
                  "status")]
  if (nrow(ch)) {
    cat("\n")
    print.data.frame(utils::head(ch, 10), right = FALSE, row.names = FALSE)
    if (nrow(ch) > 10) cat("...", nrow(ch) - 10, "more changed items\n")
  }
  invisible(x)
}

# ---- internal: shared --------------------------------------------------------

.fm_eval_levels <- c("LOST", "NEW WRONG CANDIDATE", "GAINED", "wrong in both",
                     "correct in both")

# the words of each identity ("" / NA = none)
.fm_words <- function(x) {
  lapply(x, function(s) if (is.na(s) || s == "") character(0) else
    strsplit(s, " ", fixed = TRUE)[[1]])
}

# warn when the facets were read with another lexicon
.fm_lexicon_same <- function(facets, lexicon, fn) {
  a <- attr(facets, "lexicon_id")
  b <- attr(lexicon, "lexicon_id")
  if (!is.null(a) && !is.null(b) && a != b)
    warning(fn, ": `ref` was read with another lexicon (", a, ") than ",
            "`lexicon` (", b, "). Read it with the same lexicon.",
            call. = FALSE)
  invisible(NULL)
}

# decisions: a log (latest decision per item) or current decisions; rows of
# rejected candidates (code 0) are left out
.fm_harvest_decisions <- function(decisions) {
  d <- decisions
  if (is.character(d))
    d <- utils::read.csv(d, colClasses = "character", encoding = "UTF-8")
  need <- c("query_code", "query_name", "ref_code", "ref_name", "match_code")
  miss <- need[!need %in% names(d)]
  if (!is.data.frame(d) || length(miss))
    stop("`decisions` needs the columns ", toString(need), " (missing: ",
         toString(miss), ").", call. = FALSE)
  d <- .fm_read_log(as.data.frame(d))
  d[need[-5]] <- lapply(d[need[-5]], as.character)
  if (all(c("imported_at", "round") %in% names(d)))
    d <- fm_current_decisions(d)
  d <- d[!is.na(d$match_code) & d$match_code != 0, ]
  d$ref_code[!is.na(d$ref_code) & d$ref_code == ""] <- NA
  d
}

# one workbook: one sheet per data frame; `status = TRUE` colours the
# status column of the items sheet
.fm_lexicon_xlsx <- function(sheets, file, overwrite, status = FALSE) {
  if (!requireNamespace("openxlsx", quietly = TRUE))
    stop("Package 'openxlsx' is needed to write `file`.", call. = FALSE)
  if (file.exists(file) && !overwrite)
    stop("`file` exists; use `overwrite = TRUE`.", call. = FALSE)
  wb <- openxlsx::createWorkbook()
  hdr <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#D9D9D9")
  for (nm in names(sheets)) {
    .fm_qc_put_sheet(wb, nm, as.data.frame(sheets[[nm]]), hdr)
    openxlsx::setColWidths(wb, nm, cols = seq_along(sheets[[nm]]),
                           widths = "auto")
  }
  if (status) .fm_eval_colour(wb, sheets$items)
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}

.fm_eval_colour <- function(wb, items) {
  fill <- c(LOST = "#F4CCCC", "NEW WRONG CANDIDATE" = "#FFF2CC",
            GAINED = "#D9EAD3")
  col <- match("status", names(items))
  for (s in names(fill)) {
    rows <- which(items$status == s) + 1
    if (length(rows))
      openxlsx::addStyle(wb, "items", openxlsx::createStyle(fgFill = fill[[s]]),
                         rows = rows, cols = col)
  }
}

# ---- internal: harvest -------------------------------------------------------

# reference identities of the decided items: from `ref` by code, else the
# decided reference name parsed with the lexicon
.fm_harvest_ref_words <- function(d, ref, lexicon) {
  id <- ref$identity[match(d$ref_code, ref$code)]
  miss <- is.na(id) & !is.na(d$ref_name) & d$ref_name != ""
  if (any(miss))
    id[miss] <- .fm_identity_of(d$ref_name[miss], lexicon)
  .fm_words(id)
}

.fm_harvest_empty <- function() {
  data.frame(type = character(0), word = character(0),
             canonical = character(0), match_code = numeric(0),
             example = character(0), stringsAsFactors = FALSE)
}

# decided pairs whose identities differ: one word each side = synonym
.fm_harvest_pairs <- function(d, qw, rw, codes) {
  use <- which(d$match_code %in% codes & !is.na(d$ref_code))
  rows <- lapply(use, function(i) {
    a <- unique(qw[[i]][!qw[[i]] %in% rw[[i]]])
    b <- unique(rw[[i]][!rw[[i]] %in% qw[[i]]])
    if (!length(a) || !length(b)) return(NULL)
    one <- length(a) == 1 && length(b) == 1
    data.frame(type = if (one) "synonym" else "multi_word",
               word = paste(a, collapse = " "),
               canonical = paste(b, collapse = " "),
               match_code = d$match_code[i],
               example = paste0(d$query_name[i], " -> ", d$ref_name[i]),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, c(list(.fm_harvest_empty()), rows))
}

# query words that no reference identity has
.fm_harvest_unknown <- function(d, qw, known) {
  rows <- lapply(seq_len(nrow(d)), function(i) {
    w <- unique(qw[[i]][!qw[[i]] %in% known])
    if (!length(w)) return(NULL)
    data.frame(type = "unknown_word", word = w, canonical = "",
               match_code = d$match_code[i], example = d$query_name[i],
               stringsAsFactors = FALSE)
  })
  do.call(rbind, c(list(.fm_harvest_empty()), rows))
}

# one row per type / word / canonical, with counts and examples
.fm_harvest_collapse <- function(long, n_examples) {
  key <- paste(long$type, long$word, long$canonical, sep = "|")
  grp <- split(seq_len(nrow(long)), factor(key, unique(key)))
  out <- data.frame(
    type = long$type[vapply(grp, `[`, 1L, 1)],
    word = long$word[vapply(grp, `[`, 1L, 1)],
    canonical = long$canonical[vapply(grp, `[`, 1L, 1)],
    n_items = lengths(grp),
    match_codes = vapply(grp, function(ix)
      toString(sort(unique(long$match_code[ix]))), ""),
    examples = vapply(grp, function(ix)
      paste(utils::head(unique(long$example[ix]), n_examples),
            collapse = "; "), ""),
    stringsAsFactors = FALSE)
  ord <- order(match(out$type, c("synonym", "multi_word", "unknown_word")),
               -out$n_items, out$word)
  out <- out[ord, ]
  rownames(out) <- NULL
  out
}

# suggested table and a note for the reviewer
.fm_harvest_notes <- function(out, lexicon, vocab) {
  s <- out$type == "synonym"
  m <- out$type == "multi_word"
  u <- out$type == "unknown_word"
  blank <- rep("", nrow(out))
  out$table <- blank
  out$table[s] <- "synonyms"
  out$note <- blank
  out$note[s] <- paste0("Add '", out$word[s], " -> ", out$canonical[s],
                        "' to synonyms.csv if it holds wherever the list ",
                        "comes from; if not, give the country code as scope.")
  dup <- out$word[s][duplicated(out$word[s])]
  out$note[s & out$word %in% dup] <-
    "CONFLICT: this word is proposed with more than one meaning; review."
  out$note[s & out$word %in% lexicon$synonyms$variant] <-
    "Already a synonym (perhaps of another scope); check it."
  r <- s & out$word %in% vocab
  out$note[r] <- paste0("CAUTION: '", out$word[r], "' is itself a food word ",
                        "of the reference list. Mapping it to '",
                        out$canonical[r], "' makes those reference items ",
                        "look the same. Keep only if they are the same food.")
  out$note[m] <- paste0("Names differ by more than one word ('", out$word[m],
                        "' vs '", out$canonical[m], "'). A synonym maps one ",
                        "word to one word; decide by hand.")
  out$note[u] <- paste0("No reference name has this word: a local food name ",
                        "(synonyms), a word without identity (stopwords), a ",
                        "form word (facet_terms), or leave it.")
  nine <- u & grepl("9", out$match_codes, fixed = TRUE)
  out$note[nine] <- paste(out$note[nine], "Its item was left unmatched.")
  out$keep <- blank
  out$source <- blank
  out$scope <- blank
  out[, c("type", "word", "canonical", "table", "n_items", "match_codes",
          "examples", "note", "keep", "source", "scope")]
}

.fm_harvest_instructions <- function() {
  data.frame(instructions = c(
    "Suggested lexicon entries from reviewed decisions (fm_lexicon_harvest()).",
    "Nothing has been added to any lexicon. For each row, decide:",
    "keep: 'yes' to add the row to your project copy of the lexicon.",
    "table: the lexicon table it goes to (synonyms, stopwords, facet_terms).",
    paste("source: where the entry comes from (food list, table, reviewer);",
          "scope: 'global' or a three-letter country code."),
    "Rows marked CAUTION or CONFLICT need a close look before keeping.",
    paste("Then test the kept rows on another list with",
          "fm_lexicon_evaluate() before using them."),
    "See vignette('lexicon', package = 'foodmatchr')."
  ), stringsAsFactors = FALSE)
}

# ---- internal: evaluate ------------------------------------------------------

# answers: decided reference codes per query item of the test list
.fm_eval_answers <- function(decisions, query_codes, codes) {
  d <- .fm_harvest_decisions(decisions)
  d <- d[d$match_code %in% codes & !is.na(d$ref_code), ]
  out <- d$query_code[!d$query_code %in% query_codes]
  if (length(out))
    message(length(unique(out)), " decided item(s) are not in `query` ",
            "and are left out.")
  d <- d[d$query_code %in% query_codes, ]
  if (!nrow(d))
    stop("No item of `query` has a decision with a code in `codes`.",
         call. = FALSE)
  split(d$ref_code, factor(d$query_code, unique(d$query_code)))
}

.fm_eval_match <- function(lists, lex, identity_min, k, ...) {
  cl <- lists$cols
  q <- fm_facets(lists$query, cl[1], cl[2], lexicon = lex)
  r <- fm_facets(lists$ref, cl[3], cl[4], lexicon = lex)
  fm_match(q, r, identity_min = identity_min, k = k, lexicon = lex,
           ...)$candidates
}

# top candidate of each item, whether it is an answer, and whether an
# answer is among the k candidates
.fm_eval_side <- function(qc, cand, key, k, nm) {
  top <- cand[cand$rank == 1, ]
  i <- match(qc, top$query_code)
  t1 <- top$ref_code[i]
  out <- data.frame(
    top1 = ifelse(is.na(t1), "(no candidate)",
                  paste(t1, top$ref_name[i])),
    correct = vapply(seq_along(qc), function(j) !is.na(t1[j]) &&
                       t1[j] %in% key[[qc[j]]], TRUE),
    in_top = vapply(qc, function(a)
      any(cand$ref_code[cand$query_code == a] %in% key[[a]]), TRUE),
    stringsAsFactors = FALSE)
  names(out) <- paste0(c("top1_", "correct_", paste0("in_top", k, "_")), nm)
  out
}

.fm_eval_status <- function(items) {
  a <- items$correct_current
  b <- items$correct_new
  st <- rep("wrong in both", nrow(items))
  st[a & b] <- "correct in both"
  st[!a & b] <- "GAINED"
  st[a & !b] <- "LOST"
  st[!a & !b & items$top1_current == "(no candidate)" &
       items$top1_new != "(no candidate)"] <- "NEW WRONG CANDIDATE"
  st
}

.fm_eval_verdict <- function(gained, lost, new_wrong) {
  if (lost > 0 || new_wrong > 0)
    return(paste0("REVIEW FIRST: ", lost, " item(s) LOST and ", new_wrong,
                  " with a NEW WRONG CANDIDATE. Find the entries that cause ",
                  "them, change or drop them, and test again."))
  if (gained > 0)
    return(paste0("ADOPT: ", gained, " item(s) GAINED, none lost."))
  "NO CHANGE: the new lexicon changes no top candidate on this list."
}

.fm_eval_result <- function(items, k, codes, current, new, identity_min) {
  n <- function(s) sum(items$status == s)
  verdict <- .fm_eval_verdict(n("GAINED"), n("LOST"),
                              n("NEW WRONG CANDIDATE"))
  tk <- paste0("in_top", k, "_")
  summary <- data.frame(
    measure = c(paste0("items with an answer (codes ", toString(codes), ")"),
                "top candidate correct", paste0("answer in top ", k)),
    current = c(nrow(items), sum(items$correct_current),
                sum(items[[paste0(tk, "current")]])),
    new = c(nrow(items), sum(items$correct_new),
            sum(items[[paste0(tk, "new")]])),
    stringsAsFactors = FALSE)
  structure(list(
    summary = summary, items = items, verdict = verdict,
    settings = list(current = attr(current, "lexicon_id"),
                    new = attr(new, "lexicon_id"), codes = codes, k = k,
                    identity_min = identity_min)),
    class = "fm_lexicon_evaluation")
}

# identities of a character vector of names (none for an empty vector)
.fm_identity_of <- function(x, lexicon) {
  if (!length(x)) return(character(0))
  fm_facets(x, lexicon = lexicon)$identity
}
