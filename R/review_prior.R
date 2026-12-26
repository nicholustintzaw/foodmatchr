# Earlier decisions as suggestions (fm_review_export(prior_decisions = ...)):
# read the earlier final decision list, then label the rows of the review
# sheet with it, or add a prior_suggestion row when the earlier reference item
# is not among the candidates. Nothing is selected for the reviewer.

# the optional reuse steps of fm_review_export(): name groups (#14 part a)
# and earlier decisions as suggestions (#14 part b)
.fm_reuse_options <- function(rev, group_repeats, prior_decisions,
                              prior_source, ref_list, candidate_flag) {
  if (isTRUE(group_repeats)) rev <- .fm_name_groups(rev)
  if (is.null(prior_decisions)) return(rev)
  .fm_add_prior(rev, .fm_read_prior(prior_decisions, prior_source, ref_list),
                candidate_flag)
}

# all earlier decisions of each query item (the prior_decision labels of its
# rows joined by "; "), named by query_code; NA for items without one
.fm_prior_item_labels <- function(rev) {
  v <- ifelse(.fm_blank(rev$prior_decision), NA, rev$prior_decision)
  lab <- tapply(v, rev$query_code,
                function(x) paste(unique(x[!is.na(x)]), collapse = "; "))
  lab <- stats::setNames(as.character(lab), names(lab))
  lab[lab == ""] <- NA
  lab
}

# decision log with the earlier decisions of each item in column
# prior_decision, after source_row (and copied_from); unchanged for a review
# sheet without the prior_decision column
.fm_log_add_prior <- function(log, rev) {
  if (!"prior_decision" %in% names(rev)) return(log)
  pd <- unname(.fm_prior_item_labels(rev)[log$query_code])
  k <- max(match(c("source_row", "copied_from"), names(log)), na.rm = TRUE)
  cbind(log[, seq_len(k), drop = FALSE], prior_decision = pd,
        log[, -seq_len(k), drop = FALSE], stringsAsFactors = FALSE)
}

# the earlier decisions: one row per cleaned query name x reference item, with
# the label shown in `prior_decision`; reference codes not in `ref_list` are
# left out (with a message)
.fm_read_prior <- function(prior, prior_source, ref_list) {
  if (is.character(prior) && length(prior) == 1)
    prior <- utils::read.csv(prior, colClasses = "character",
                             encoding = "UTF-8")
  if (!is.data.frame(prior))
    stop("`prior_decisions` must be a data frame or a CSV path.",
         call. = FALSE)
  miss <- setdiff(c("query_name", "ref_code", "match_code"), names(prior))
  if (length(miss))
    stop("`prior_decisions` needs the columns: ", toString(miss),
         call. = FALSE)
  pr <- data.frame(
    key = fm_clean(as.character(prior$query_name)),
    ref_code = as.character(prior$ref_code),
    ref_name = if ("ref_name" %in% names(prior))
      as.character(prior$ref_name) else NA_character_,
    match_code = suppressWarnings(as.integer(prior$match_code)),
    note = if ("final_note" %in% names(prior))
      as.character(prior$final_note) else NA_character_,
    stringsAsFactors = FALSE)
  pr$ref_code[.fm_blank(pr$ref_code)] <- NA
  pr <- .fm_prior_known(pr, ref_list)
  codes <- fm_match_codes()
  pr$label <- paste0("code ", pr$match_code, " ",
                     codes$label[match(pr$match_code, codes$code)], " (",
                     prior_source, ")")
  has_note <- !.fm_blank(pr$note)
  pr$label[has_note] <- paste0(pr$label[has_note], ": ", pr$note[has_note])
  unique(pr[, c("key", "ref_code", "ref_name", "label")])
}

# earlier reference codes that are not in the current reference list (first
# column of `ref_list`) are left out, with a message; not checked without it
.fm_prior_known <- function(pr, ref_list) {
  if (is.null(ref_list)) return(pr)
  unknown <- !is.na(pr$ref_code) &
    !pr$ref_code %in% as.character(ref_list[[1]])
  if (any(unknown))
    message("prior_decisions: ", length(unique(pr$ref_code[unknown])),
            " earlier reference code(s) not in ref_list, left out: ",
            toString(unique(pr$ref_code[unknown])))
  pr[!unknown, ]
}

# label the rows of the review sheet with the earlier decisions of their
# query name: the candidate row of the earlier reference item, or the manual
# row for an earlier "unmatched"; other earlier items get a prior_suggestion
# row. Several earlier decisions on one row are joined with "; ".
.fm_add_prior <- function(rev, pr, candidate_flag) {
  rev$prior_decision <- NA_character_
  it <- rev[!duplicated(rev$query_code), c("query_code", "query_name")]
  it$key <- fm_clean(it$query_name)
  hit <- merge(it[, c("query_code", "key")], pr, by = "key")
  if (!nrow(hit)) return(rev)
  hk <- paste(hit$query_code, ifelse(is.na(hit$ref_code), "", hit$ref_code),
              sep = "|")
  lab <- tapply(hit$label, hk, paste, collapse = "; ")
  hit <- hit[!duplicated(hk), ]
  hit$label <- unname(lab[hk[!duplicated(hk)]])
  hk <- hk[!duplicated(hk)]
  rk <- paste(rev$query_code,
              ifelse(rev$row_type == "manual_entry", "", rev$ref_code),
              sep = "|")
  rev$prior_decision <- unname(lab[rk])
  add <- hit[!hk %in% rk, ]
  if (!nrow(add)) return(rev)
  .fm_bind_fill(rev, .fm_prior_rows(rev, add, candidate_flag))
}

# prior_suggestion rows for the earlier reference items that are not
# candidates: the item's code, name, candidate flag and name group, the
# earlier reference item and its label; rank 98 (before the manual row)
.fm_prior_rows <- function(rev, add, candidate_flag) {
  keep <- intersect(c("query_code", "query_name", candidate_flag,
                      "name_group"), names(rev))
  new <- rev[match(add$query_code, rev$query_code), keep, drop = FALSE]
  new$row_type <- "prior_suggestion"
  new$ref_code <- add$ref_code
  new$ref_name <- add$ref_name
  new$rank <- 98L
  new$prior_decision <- add$label
  rownames(new) <- NULL
  new
}
