# Check of fm_review_qc() for earlier decisions (fm_review_export(
# prior_decisions = ...)): items whose decision differs from the earlier
# decision for the same name. The reviewer's match_code stays the final
# decision; the check only lists the differences for the team.

# the earlier match codes in prior_decision labels, one integer vector per
# label ("code 1 ... (source); code 4 ... (source)")
.fm_prior_label_codes <- function(lab) {
  m <- regmatches(lab, gregexpr("(^|; )code [0-9]+", lab))
  lapply(m, function(x) as.integer(sub("^(; )?code ", "", x)))
}

# one row per query item whose selected rows differ from its earlier
# decisions; NULL for a review sheet without the prior_decision column.
# Items are compared by final reference code ("none" = unmatched) and match
# code; a selected row is the same when it agrees with one earlier decision.
.fm_qc_prior <- function(rev, fl) {
  if (!"prior_decision" %in% names(rev)) return(NULL)
  has <- !is.na(rev$prior_decision)
  ref <- ifelse(rev$row_type == "manual_entry", "none", rev$ref_code)[has]
  cds <- .fm_prior_label_codes(rev$prior_decision[has])
  ear <- data.frame(query_code = rep(rev$query_code[has], lengths(cds)),
                    ref = rep(ref, lengths(cds)),
                    code = as.integer(unlist(cds)),
                    stringsAsFactors = FALSE)
  k <- fl$is_sel & rev$query_code %in% ear$query_code
  sel <- rev[k, ]
  cur <- paste(sel$query_code,
               ifelse(is.na(sel$final_ref_code), "none", sel$final_ref_code))
  other_item <- !cur %in% paste(ear$query_code, ear$ref)
  other_code <- !other_item &
    !paste(cur, fl$mc[k]) %in% paste(ear$query_code, ear$ref, ear$code)
  q <- unique(sel$query_code[other_item | other_code])
  .fm_qc_prior_table(rev, fl, q, sel, other_item)
}

# the table of the check: current and earlier decision(s), what differs
.fm_qc_prior_table <- function(rev, fl, q, sel, other_item) {
  dec <- .fm_qc_decision_text(rev, fl$is_sel)
  lab <- tapply(rev$prior_decision, rev$query_code,
                function(v) paste(unique(v[!is.na(v)]), collapse = "; "))
  item_q <- unique(sel$query_code[other_item])
  data.frame(query_code = q,
             query_name = rev$query_name[match(q, rev$query_code)],
             current_decision = unname(dec[q]),
             prior_decision = unname(as.character(lab[q])),
             differs = ifelse(q %in% item_q, "other item", "other code"),
             stringsAsFactors = FALSE)
}

# the check on earlier decisions (none without the prior_decision column)
.fm_qc_checks_prior <- function(pd) {
  if (is.null(pd)) return(list())
  list(fm_qc_check(
    "review_prior_differs",
    paste0("Items whose decision differs from the earlier decision for the ",
           "same name (prior_decision): another reference item, or the ",
           "same item with another match code. One row per item."),
    pd, level = "review",
    action = paste0("Check that the change is intended and give the reason ",
                    "in final_note; your match_code stays the final ",
                    "decision.")))
}
