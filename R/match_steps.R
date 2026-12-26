# Internal steps of fm_match(): (a) identity candidates from the main-food
# words, (b)/(c) facet states and scores, then the output tables.

.fm_form_facets <- c("cooking", "preservation", "physical", "processing")
.fm_other_facets <- c("part", "maturity", "fat", "additive")

# facet objects made by an older version may lack newer facet columns
.fm_fill_facets <- function(x) {
  for (f in c(.fm_facet_cols, "implied", "food_group"))
    if (is.null(x[[f]])) x[[f]] <- NA_character_
  x
}

# words of each text ("" or NA = no words)
.fm_split_tok <- function(x) {
  lapply(x, function(s) if (is.na(s) || s == "")
    character(0) else strsplit(s, " ", fixed = TRUE)[[1]])
}

# tokens of both lists, rarity weights from the reference list and the
# inverted index token -> reference rows
.fm_identity_index <- function(query, ref, lexicon) {
  qw <- lexicon$qualifier_words
  q_tok <- .fm_split_tok(query$identity)
  r_tok <- .fm_split_tok(ref$identity)
  # compound words ("beet root" ~ "beetroot", "bean mung" ~ "mungbean"): the
  # same rule on both sides against one shared vocabulary, either word order
  vocab_all <- unique(c(unlist(q_tok), unlist(r_tok)))
  q_tok <- lapply(q_tok, .fm_glue, vocab = vocab_all)
  r_tok <- lapply(r_tok, .fm_glue, vocab = vocab_all)
  df <- table(unlist(lapply(r_tok, unique)))
  idf <- stats::setNames(log((length(r_tok) + 1) / (as.numeric(df) + 0.5)),
                         names(df))
  ix <- list(q_tok = q_tok, r_tok = r_tok,
             q_qual = .fm_split_tok(query$identity_qualifier),
             idf = idf, max_idf = max(idf),
             category_words = qw$word[qw$role == "category"],
             dish_words = qw$word[qw$role == "dish"])
  ix$r_w <- mapply(.fm_token_weights, r_tok,
                   .fm_split_tok(ref$identity_qualifier),
                   MoreArgs = list(ix = ix), SIMPLIFY = FALSE)
  ix$r_str <- vapply(r_tok, function(t) paste(sort(t), collapse = " "), "")
  ix$inv <- split(rep(seq_along(r_tok), lengths(r_tok)), unlist(r_tok))
  ix
}

# weight of each token: rarity, halved for category words, a quarter for
# qualifier words
.fm_token_weights <- function(tok, qual, ix) {
  w <- ix$idf[tok]; w[is.na(w)] <- ix$max_idf; names(w) <- tok
  w[tok %in% ix$category_words] <- w[tok %in% ix$category_words] * 0.5
  w[tok %in% qual] <- w[tok %in% qual] * 0.25
  w
}

# token score of each reference row in `pool` for the query tokens qt
.fm_token_scores <- function(qt, qwt, pool, ix) {
  if (!length(pool)) return(numeric(0))
  vapply(pool, function(j) {
    rt <- ix$r_tok[[j]]; shared <- intersect(qt, rt)
    rw <- ix$r_w[[j]]
    rec <- sum(qwt[shared]) / sum(qwt)
    pre <- sum(rw[shared]) / sum(rw)
    pen <- 0.15 * length(setdiff(intersect(rt, ix$dish_words), qt))
    max(0, min(1, 0.6 * rec + 0.4 * pre - pen))
  }, 0)
}

# no reference row passes on the tokens: use the closely spelled ones
# (string similarity >= 0.85), if any; otherwise keep the scores `sc`
.fm_string_fallback <- function(qs, ix, identity_min, sc) {
  all_str <- 1 - stringdist::stringdist(qs, ix$r_str, method = "jw", p = 0.1)
  fb <- which(all_str >= max(identity_min, 0.85))
  if (!length(fb)) return(sc)
  list(pool = fb, tok = rep(0, length(fb)), str = all_str[fb],
       id = all_str[fb], channel = "string_fallback")
}

# stage (a) for query item i: its identity candidates (NULL if none)
.fm_identity_one <- function(i, ix, identity_min, string_weight,
                             string_fallback) {
  qt <- ix$q_tok[[i]]
  if (!length(qt)) return(NULL)
  qwt <- .fm_token_weights(qt, ix$q_qual[[i]], ix)
  qs <- paste(sort(qt), collapse = " ")
  pool <- unique(unlist(ix$inv[intersect(qt, names(ix$inv))]))
  tok <- .fm_token_scores(qt, qwt, pool, ix)
  str <- if (length(pool)) 1 - stringdist::stringdist(
    qs, ix$r_str[pool], method = "jw", p = 0.1) else numeric(0)
  sc <- list(pool = pool, tok = tok, str = str,
             id = (1 - string_weight) * tok + string_weight * str,
             channel = "identity_tokens")
  if (!any(sc$id >= identity_min) && string_fallback)
    sc <- .fm_string_fallback(qs, ix, identity_min, sc)
  keep <- sc$id >= identity_min
  if (!any(keep)) return(NULL)
  data.frame(q_index = i, r_index = sc$pool[keep], channel = sc$channel,
             token_score = round(sc$tok[keep], 4),
             string_score = round(sc$str[keep], 4),
             identity_score = round(sc$id[keep], 4),
             stringsAsFactors = FALSE)
}

# stage (a) for all query items: candidate pairs, and which items have none
.fm_identity_stage <- function(ix, identity_min, string_weight,
                               string_fallback) {
  rows <- lapply(seq_along(ix$q_tok), .fm_identity_one, ix = ix,
                 identity_min = identity_min, string_weight = string_weight,
                 string_fallback = string_fallback)
  cand <- do.call(rbind, rows)
  if (is.null(cand)) cand <- data.frame(q_index = integer(0),
                                        r_index = integer(0))
  list(cand = cand, no_id = vapply(rows, is.null, TRUE))
}

# stages (b) and (c): facet states and scores of each candidate pair
.fm_facet_stage <- function(cand, query, ref) {
  for (f in c(.fm_form_facets, .fm_other_facets)) {
    cand[[paste0("state_", f)]] <- fm_compare_facets(
      query[[f]][cand$q_index], ref[[f]][cand$r_index])
    # both values come only from implied rules: no evidence either way
    both_imp <- .fm_has_implied(query$implied[cand$q_index], f) &
                .fm_has_implied(ref$implied[cand$r_index], f)
    cand[[paste0("state_", f)]][both_imp] <- "both_not_stated"
  }
  cand$form_score  <- .fm_facet_score(cand, .fm_form_facets)
  cand$other_score <- .fm_facet_score(cand, .fm_other_facets)
  cand$form_conflict <- rowSums(cand[paste0("state_", .fm_form_facets)] ==
                                  "conflict") > 0
  cand$form_gap <- .fm_gap_text(cand, query, .fm_form_facets)
  cand
}

.fm_filter_cands <- function(cand, form_min, drop_conflict, other_min) {
  if (!is.null(form_min)) cand <- cand[cand$form_score >= form_min, ]
  if (drop_conflict) cand <- cand[!cand$form_conflict, ]
  if (!is.null(other_min)) cand <- cand[cand$other_score >= other_min, ]
  cand
}

# output columns: codes and names, scores and states, then the words read
# for each facet on both sides
.fm_candidate_table <- function(cand, query, ref) {
  qi <- cand$q_index; ri <- cand$r_index
  out <- data.frame(
    query_code = query$code[qi], query_name = query$name[qi],
    ref_code = ref$code[ri], ref_name = ref$name[ri],
    cand[, setdiff(names(cand), c("q_index", "r_index")), drop = FALSE],
    q_identity = query$identity[qi], r_identity = ref$identity[ri],
    stringsAsFactors = FALSE)
  for (f in c(.fm_form_facets, .fm_other_facets)) {
    out[[paste0("q_", f)]] <- query[[f]][qi]
    out[[paste0("r_", f)]] <- ref[[f]][ri]
  }
  out$q_implied <- query$implied[qi]
  out$r_implied <- ref$implied[ri]
  out$q_food_group <- query$food_group[qi]
  out$r_food_group <- ref$food_group[ri]
  out$r_descriptor <- if (is.null(ref$descriptor)) NA_character_ else
    ref$descriptor[ri]
  out
}

# query items with no candidate: none at (a), or all removed at (b)/(c)
.fm_no_match_table <- function(query, no_id, lost) {
  nim <- query[c(which(no_id), lost), c("code", "name", "identity"),
               drop = FALSE]
  nim$stage_failed <- c(rep("a_identity", sum(no_id)),
                        rep("b_c_filters", length(lost)))
  class(nim) <- "data.frame"; rownames(nim) <- NULL
  nim
}
