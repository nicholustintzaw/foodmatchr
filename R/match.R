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
#'   words).
#'
#' @return An object of class `fm_candidates`, a list with:
#'   * `candidates`: one row per query x candidate, with codes and names of
#'     both sides, rank, component scores, the state of every facet and both
#'     sides' facet values;
#'   * `no_identity_match`: query items that failed stage (a);
#'   * `settings`: the arguments used.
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
  # facet objects made by an older version may lack newer facet columns
  for (f in c(.fm_facet_cols, "implied")) {
    if (is.null(query[[f]])) query[[f]] <- NA_character_
    if (is.null(ref[[f]])) ref[[f]] <- NA_character_
  }

  qw <- lexicon$qualifier_words
  category_words <- qw$word[qw$role == "category"]
  dish_words <- qw$word[qw$role == "dish"]

  split_tok <- function(x) lapply(x, function(s) if (is.na(s) || s == "")
    character(0) else strsplit(s, " ", fixed = TRUE)[[1]])
  q_tok <- split_tok(query$identity);     r_tok <- split_tok(ref$identity)
  q_qual <- split_tok(query$identity_qualifier)
  r_qual <- split_tok(ref$identity_qualifier)

  # compound words ("beet root" ~ "beetroot", "bean mung" ~ "mungbean"): the
  # same rule on both sides against one shared vocabulary, either word order
  vocab_all <- unique(c(unlist(q_tok), unlist(r_tok)))
  q_tok <- lapply(q_tok, .fm_glue, vocab = vocab_all)
  r_tok <- lapply(r_tok, .fm_glue, vocab = vocab_all)

  # rarity weights from the reference list
  df <- table(unlist(lapply(r_tok, unique)))
  idf <- stats::setNames(log((length(r_tok) + 1) / (as.numeric(df) + 0.5)),
                         names(df))
  max_idf <- max(idf)
  wfun <- function(tok, qual) {
    w <- idf[tok]; w[is.na(w)] <- max_idf; names(w) <- tok
    w[tok %in% category_words] <- w[tok %in% category_words] * 0.5
    w[tok %in% qual] <- w[tok %in% qual] * 0.25
    w
  }
  r_w <- mapply(wfun, r_tok, r_qual, SIMPLIFY = FALSE)
  r_str <- vapply(r_tok, function(t) paste(sort(t), collapse = " "), "")

  # inverted index token -> reference rows
  inv <- split(rep(seq_along(r_tok), lengths(r_tok)), unlist(r_tok))

  rows <- vector("list", length(q_tok))
  no_id <- logical(length(q_tok))
  for (i in seq_along(q_tok)) {
    qt <- q_tok[[i]]
    if (!length(qt)) { no_id[i] <- TRUE; next }
    qwt <- wfun(qt, q_qual[[i]])
    qs <- paste(sort(qt), collapse = " ")
    pool <- unique(unlist(inv[intersect(qt, names(inv))]))
    channel <- "identity_tokens"
    tok_sc <- numeric(0)
    if (length(pool)) {
      tok_sc <- vapply(pool, function(j) {
        rt <- r_tok[[j]]; shared <- intersect(qt, rt)
        rw <- r_w[[j]]
        rec <- sum(qwt[shared]) / sum(qwt)
        pre <- sum(rw[shared]) / sum(rw)
        pen <- 0.15 * length(setdiff(intersect(rt, dish_words), qt))
        max(0, min(1, 0.6 * rec + 0.4 * pre - pen))
      }, 0)
    }
    str_sc <- if (length(pool)) 1 - stringdist::stringdist(
      qs, r_str[pool], method = "jw", p = 0.1) else numeric(0)
    id_sc <- (1 - string_weight) * tok_sc + string_weight * str_sc
    keep <- id_sc >= identity_min
    if (!any(keep) && string_fallback) {
      all_str <- 1 - stringdist::stringdist(qs, r_str, method = "jw", p = 0.1)
      # fallback needs close spelling
      fb <- which(all_str >= max(identity_min, 0.85))
      if (length(fb)) {
        pool <- fb; tok_sc <- rep(0, length(fb)); str_sc <- all_str[fb]
        id_sc <- str_sc; keep <- rep(TRUE, length(fb))
        channel <- "string_fallback"
      }
    }
    if (!any(keep)) { no_id[i] <- TRUE; next }
    rows[[i]] <- data.frame(q_index = i, r_index = pool[keep],
                            channel = channel,
                            token_score = round(tok_sc[keep], 4),
                            string_score = round(str_sc[keep], 4),
                            identity_score = round(id_sc[keep], 4),
                            stringsAsFactors = FALSE)
  }
  cand <- do.call(rbind, rows)
  if (is.null(cand)) cand <- data.frame(q_index = integer(0),
                                        r_index = integer(0))

  # stages (b) and (c): facet states and scores
  form_f  <- c("cooking", "preservation", "physical", "processing")
  other_f <- c("part", "maturity", "fat", "additive")
  for (f in c(form_f, other_f)) {
    cand[[paste0("state_", f)]] <- fm_compare_facets(
      query[[f]][cand$q_index], ref[[f]][cand$r_index])
    # both values come only from implied rules: no evidence either way
    both_imp <- .fm_has_implied(query$implied[cand$q_index], f) &
                .fm_has_implied(ref$implied[cand$r_index], f)
    cand[[paste0("state_", f)]][both_imp] <- "both_not_stated"
  }
  cand$form_score  <- .fm_facet_score(cand, form_f)
  cand$other_score <- .fm_facet_score(cand, other_f)
  cand$form_conflict <- rowSums(cand[paste0("state_", form_f)] ==
                                  "conflict") > 0
  cand$form_gap <- .fm_gap_text(cand, query, form_f)

  if (!is.null(form_min)) cand <- cand[cand$form_score >= form_min, ]
  if (drop_conflict) cand <- cand[!cand$form_conflict, ]
  if (!is.null(other_min)) cand <- cand[cand$other_score >= other_min, ]
  # items whose candidates were all removed at (b)/(c) are reported too
  lost <- setdiff(which(!no_id), unique(cand$q_index))

  # output columns
  out <- data.frame(
    query_code = query$code[cand$q_index],
    query_name = query$name[cand$q_index],
    ref_code = ref$code[cand$r_index],
    ref_name = ref$name[cand$r_index],
    cand[, setdiff(names(cand), c("q_index", "r_index")), drop = FALSE],
    q_identity = query$identity[cand$q_index],
    r_identity = ref$identity[cand$r_index],
    stringsAsFactors = FALSE)
  for (f in c(form_f, other_f)) {
    out[[paste0("q_", f)]] <- query[[f]][cand$q_index]
    out[[paste0("r_", f)]] <- ref[[f]][cand$r_index]
  }
  out$q_implied <- query$implied[cand$q_index]
  out$r_implied <- ref$implied[cand$r_index]
  out$r_descriptor <- if (is.null(ref$descriptor)) NA_character_ else
    ref$descriptor[cand$r_index]
  out <- fm_rerank(out, weights = weights, sort = sort,
                   identity_band = identity_band)
  out <- out[out$rank <= k, ]
  rownames(out) <- NULL

  nim <- query[c(which(no_id), lost), c("code", "name", "identity"),
               drop = FALSE]
  nim$stage_failed <- c(rep("a_identity", sum(no_id)),
                        rep("b_c_filters", length(lost)))
  class(nim) <- "data.frame"; rownames(nim) <- NULL

  structure(list(
    candidates = out, no_identity_match = nim,
    settings = list(identity_min = identity_min, form_min = form_min,
                    other_min = other_min,
                    drop_conflict = drop_conflict, k = k, weights = weights,
                    sort = sort,
                    identity_band = identity_band,
                    string_weight = string_weight,
                    string_fallback = string_fallback, n_query = nrow(query),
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
  invisible(x)
}

# ---- internal ----------------------------------------------------------------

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
