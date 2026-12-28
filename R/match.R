#' Propose candidate matches in a fixed hierarchy
#'
#' Compares every query (diet) item with the reference (Intake / EI) list in
#' three stages:
#'
#' * **Stage (a), identity.** Reference items sharing at least one identity
#'   token with the query (after synonyms and compound words such as
#'   "beet root" / "beetroot") are scored on identity. Candidates below
#'   `identity_min` are dropped. Query items with no candidate left **stop
#'   here**. They are returned in `no_identity_match` for manual search,
#'   proxy rules or an "unmatched" decision.
#' * **Stage (b), form.** Cooking, preservation, physical form and processing
#'   (processed / unprocessed meat, refined / dehulled grain) are
#'   compared with [fm_compare_facets()]. With `form_min = NULL` (the
#'   default), this stage only ranks and flags. Set `form_min` to drop
#'   candidates below it, and `drop_conflict = TRUE` to drop candidates whose
#'   form contradicts the query (raw vs fried).
#' * **Stage (c), other facets.** Part, maturity, fat and additive. They rank
#'   and flag, with an optional `other_min`.
#'
#' Every candidate row carries the reference item's code (`ref_code`, for
#' example the Intake `fmdcode`), so it can be taken straight from the review
#' output.
#'
#' @param query,ref [fm_facets()] outputs for the diet list and the
#'   reference list. The `code` column of `ref` is used as `ref_code`.
#' @param identity_min Required. Minimum identity score (0-1) to pass stage
#'   (a). There is no default; choose it for your data (for example with a
#'   benchmark on past decisions).
#' @param form_min,other_min Optional cut-offs (0-1) for stages (b) and (c);
#'   `NULL` = rank only.
#' @param drop_conflict Drop candidates with a conflicting form facet.
#' @param k Maximum candidates kept per query item after sorting.
#' @param weights,sort,identity_band Passed to [fm_rerank()].
#' @param string_weight Share (0-1) of the identity score taken from string
#'   similarity of the identity tokens. The rest comes from IDF-weighted
#'   token overlap.
#' @param string_fallback If `TRUE`, query items without any token-sharing
#'   candidate are compared by string similarity of identity tokens against
#'   the whole reference list. This catches typos. Those rows get
#'   `channel = "string_fallback"`.
#' @param lexicon An [fm_lexicon()] object (needed for qualifier and dish
#'   words). Use the same lexicon that made `query` and `ref`: a warning is
#'   given when the records of the three differ (see "Lexicon record" in
#'   [fm_lexicon()]), because the same name can then be read differently on
#'   each side. [fm_run_match()] always uses one lexicon.
#'
#' @return An object of class `fm_candidates`, a list with:
#'   * `candidates`: one row per query x candidate, with codes and names of
#'     both sides, rank, component scores, the state of every facet and both
#'     sides' facet values;
#'   * `no_identity_match`: query items that failed stage (a);
#'   * `settings`: the arguments used, and `lexicon`, the record of the
#'     lexicon used (all three records when they differ).
#' @export
#' @examples
#' ex <- function(f) read.csv(system.file("extdata", "examples", f,
#'                                        package = "foodmatchr"),
#'                            colClasses = "character")
#' q <- fm_facets(ex("example_diet.csv"), code = "code", name = "name_en",
#'                source = "diet")
#' r <- fm_facets(ex("example_reference.csv"), code = "code",
#'                name = "name_en", source = "reference")
#' m <- fm_match(q, r, identity_min = 0.3, k = 3)
#' head(m$candidates[, c("query_name", "ref_code", "ref_name", "rank",
#'                       "identity_score", "form_score", "total",
#'                       "form_gap")])
fm_match <- function(query, ref, identity_min, form_min = NULL,
                     other_min = NULL, drop_conflict = FALSE, k = 10,
                     weights = c(identity = 0.70, form = 0.20, other = 0.10),
                     sort = c("banded", "weighted", "lexicographic"),
                     identity_band = 0.10, string_weight = 0.25,
                     string_fallback = TRUE, lexicon = fm_lexicon()) {
  if (missing(identity_min)) stop("`identity_min` must be set by the user.",
                                  call. = FALSE)
  sort <- match.arg(sort)
  stopifnot(inherits(query, "fm_facets"), inherits(ref, "fm_facets"),
            identity_min >= 0, identity_min <= 1, string_weight >= 0,
            string_weight <= 1)
  lex_id <- .fm_match_lexicon(query, ref, lexicon)
  query <- .fm_fill_facets(query); ref <- .fm_fill_facets(ref)

  # stage (a): identity; stages (b) and (c): facets and filters
  ix <- .fm_identity_index(query, ref, lexicon)
  a <- .fm_identity_stage(ix, identity_min, string_weight, string_fallback)
  cand <- .fm_filter_cands(.fm_facet_stage(a$cand, query, ref), form_min,
                           drop_conflict, other_min)
  # items whose candidates were all removed at (b)/(c) are reported too
  lost <- setdiff(which(!a$no_id), unique(cand$q_index))

  out <- fm_rerank(.fm_candidate_table(cand, query, ref), weights = weights,
                   sort = sort, identity_band = identity_band)
  out <- out[out$rank <= k, ]
  rownames(out) <- NULL
  structure(list(
    candidates = out,
    no_identity_match = .fm_no_match_table(query, a$no_id, lost),
    settings = list(identity_min = identity_min, form_min = form_min,
                    other_min = other_min,
                    drop_conflict = drop_conflict, k = k, weights = weights,
                    sort = sort,
                    identity_band = identity_band,
                    string_weight = string_weight,
                    string_fallback = string_fallback, lexicon = lex_id,
                    n_query = nrow(query),
                    n_reference = nrow(ref),
                    run_at = format(Sys.time(), "%Y-%m-%d %H:%M"))),
    class = "fm_candidates")
}

#' Score and rank candidates
#'
#' Builds the total score from the three components and ranks candidates
#' within each query item. You can call it again on `fm_match()$candidates`
#' to try other weights or sorting rules without re-matching.
#'
#' * `identity_score` (0-1): from [fm_match()]. It mixes IDF-weighted token
#'   overlap with string similarity of the identity tokens only.
#' * `form_score` (0-1): mean over cooking / preservation / physical, with
#'   `match` = 1, `ref_not_stated` / `query_not_stated` = 0.5,
#'   `conflict` = 0. `both_not_stated` is left out, and a score of 1 is used
#'   when nothing is stated on either side.
#' * `other_score`: the same rule over part / maturity / fat / additive.
#' * `total` = weighted mean of the three.
#'
#' Sorting rules:
#' * `"banded"` (default): by identity band (`floor(identity_score /
#'   identity_band)`), then by `total`. Form re-orders candidates of
#'   similar identity but never lifts a weak identity above a strong one.
#' * `"weighted"`: by `total` only.
#' * `"lexicographic"`: by identity, then form, then other.
#'
#' @param candidates A data frame with `query_code`, `identity_score`,
#'   `form_score`, `other_score`.
#' @param weights Named numeric vector with `identity`, `form`, `other`.
#' @param sort Sorting rule.
#' @param identity_band Band width for `sort = "banded"`.
#' @return `candidates` with `total` and `rank` added, sorted by query and
#'   rank.
#' @examples
#' ex <- function(f) read.csv(system.file("extdata", "examples", f,
#'                                        package = "foodmatchr"),
#'                            colClasses = "character")
#' q <- fm_facets(ex("example_diet.csv"), code = "code", name = "name_en",
#'                source = "diet")
#' r <- fm_facets(ex("example_reference.csv"), code = "code",
#'                name = "name_en", source = "reference")
#' m <- fm_match(q, r, identity_min = 0.3, k = 3)   # default: banded sort
#' cols <- c("query_name", "rank", "ref_name", "identity_score", "form_score",
#'           "total")
#' egg <- function(x) x[x$query_name == "Egg, hen, poached", cols]
#' egg(m$candidates)
#' # re-rank the same candidates with more weight on form, without matching
#' # again
#' w <- fm_rerank(m$candidates,
#'                weights = c(identity = 0.4, form = 0.5, other = 0.1),
#'                sort = "weighted")
#' egg(w)
#' @export
fm_rerank <- function(candidates,
                      weights = c(identity = 0.70, form = 0.20, other = 0.10),
                      sort = c("banded", "weighted", "lexicographic"),
                      identity_band = 0.10) {
  sort <- match.arg(sort)
  stopifnot(all(c("identity", "form", "other") %in% names(weights)))
  w <- weights[c("identity", "form", "other")] /
    sum(weights[c("identity", "form", "other")])
  x <- candidates
  if (!nrow(x)) { x$total <- numeric(0); x$rank <- integer(0); return(x) }
  x$total <- round(w[["identity"]] * x$identity_score +
                     w[["form"]] * x$form_score +
                     w[["other"]] * x$other_score, 4)
  band <- floor(x$identity_score / identity_band + 1e-9)
  ord <- switch(sort,
    banded        = order(x$query_code, -band, -x$total, -x$identity_score),
    weighted      = order(x$query_code, -x$total, -x$identity_score),
    lexicographic = order(x$query_code, -x$identity_score, -x$form_score,
                          -x$other_score))
  x <- x[ord, ]
  x$rank <- stats::ave(seq_len(nrow(x)), x$query_code, FUN = seq_along)
  rownames(x) <- NULL
  x
}

#' @export
print.fm_candidates <- function(x, ...) {
  s <- x$settings
  n_q <- length(unique(x$candidates$query_code))
  cat("<fm_candidates>\n")
  cat("  query items       :", s$n_query, "\n")
  cat("  with candidates   :", n_q, "\n")
  cat("  no identity match :", nrow(x$no_identity_match), "\n")
  cat("  candidate rows    :", nrow(x$candidates), "(k =", s$k, ")\n")
  cat("  cut-offs          : identity >=", s$identity_min,
      "| form >=", if (is.null(s$form_min)) "rank only" else s$form_min,
      "| other >=", if (is.null(s$other_min)) "rank only" else s$other_min,
      "| drop conflict:", s$drop_conflict, "\n")
  cat("  sorting           :", s$sort, "\n")
  if (!is.null(s$lexicon)) cat("  lexicon           :", s$lexicon, "\n")
  invisible(x)
}

# ---- internal ----------------------------------------------------------------

# the lexicon record of a match. The query facets, the reference facets and
# `lexicon` (qualifier words) should come from one lexicon; when they do not,
# a warning names them and all three are recorded. Facets without a record
# (made by hand or by an older version) are not compared.
.fm_match_lexicon <- function(query, ref, lexicon) {
  ids <- c(query = attr(query, "lexicon_id"), reference = attr(ref,
                                                                "lexicon_id"),
           matching = attr(lexicon, "lexicon_id"))
  if (!length(ids)) return(NULL)
  if (length(unique(ids)) == 1) return(unname(ids[1]))
  rec <- paste0(names(ids), ": ", ids, collapse = "; ")
  warning("The lists were read with different lexicons (", rec, "). ",
          "The same name can then be read differently on each side. ",
          "Pass the same `lexicon` to fm_facets() for both lists and to ",
          "fm_match(), or use fm_run_match().", call. = FALSE)
  rec
}

.fm_glue <- function(t, vocab) {
  if (length(t) < 2) return(t)
  out <- t
  for (i in seq_along(t)) {
    for (a in seq_along(t)[-i]) {                # any pair, either order
      cw <- paste0(t[i], t[a])
      if (cw %in% vocab && all(t[c(i, a)] %in% out)) out <- unique(
        c(setdiff(out, t[c(i, a)]), cw))
    }
  }
  out
}

.fm_facet_score <- function(cand, facets) {
  if (!nrow(cand)) return(numeric(0))
  val <- c(match = 1, conflict = 0, ref_not_stated = 0.5,
           query_not_stated = 0.5, both_not_stated = NA)
  m <- vapply(facets, function(f) unname(val[cand[[paste0("state_", f)]]]),
              numeric(nrow(cand)))
  if (is.null(dim(m))) m <- matrix(m, nrow = 1)
  s <- rowMeans(m, na.rm = TRUE)
  s[is.nan(s)] <- 1
  round(unname(s), 4)
}

# default states that are not a real gap when the reference is generic
.fm_default_values <- c("raw", "fresh", "whole", "unprocessed")

.fm_gap_text <- function(cand, query, facets) {
  if (!nrow(cand)) return(character(0))
  g <- vapply(facets, function(f) {
    st <- cand[[paste0("state_", f)]]
    qv <- query[[f]][cand$q_index]
    qv_real <- vapply(strsplit(ifelse(is.na(qv), "", qv), "|", fixed = TRUE),
                      function(v) paste(setdiff(v, .fm_default_values),
                                        collapse = "|"), "")
    out <- rep(NA_character_, length(st))
    out[which(st == "conflict")] <- paste0(f, ": conflict")
    gap <- which(st == "ref_not_stated" & qv_real != "")
    out[gap] <- paste0(f, ": ", qv_real[gap], " -> generic")
    out
  }, character(nrow(cand)))
  if (is.null(dim(g))) g <- matrix(g, nrow = 1)
  apply(g, 1, function(r) {
    r <- r[!is.na(r)]; if (length(r)) paste(r, collapse = "; ") else ""
  })
}

# TRUE where the facet value was filled by an implied rule
# ("physical=whole; ...")
.fm_has_implied <- function(implied, f) {
  !is.na(implied) & grepl(paste0("(^|; )", f, "="), implied)
}
