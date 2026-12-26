# Internal steps of fm_review_qc(): read and prepare the review sheet, flag
# the rows, build the tables, then define the checks (in four groups).

# empty cell: NA or only spaces
.fm_blank <- function(v) is.na(v) | trimws(v) == ""

# TRUE where any of the columns `cols` (those present) is filled in; FALSE
# (length 1) when none of them is present
.fm_any_filled <- function(rev, cols) {
  Reduce(`|`, lapply(intersect(cols, names(rev)),
                     function(cc) !.fm_blank(rev[[cc]])), FALSE)
}

# query_code (also when dropped), absent reviewer columns as empty, text
# columns as character with empty cells as NA, and the Excel row number
.fm_qc_prepare <- function(rev) {
  if (!"query_code" %in% names(rev))
    rev$query_code <- sub("[|][^|]*$", "", as.character(rev$review_id))
  absent <- setdiff(c(.fm_reviewer_cols, "round"),
                    c(names(rev), .fm_optional_off(rev)))
  for (cc in absent) rev[[cc]] <- NA
  for (cc in names(rev)) if (!is.numeric(rev[[cc]]) ||
                             cc %in% c("select_final", "match_code",
                                       "apply_to_repeats"))
    rev[[cc]] <- as.character(rev[[cc]])
  for (cc in names(rev))
    if (is.character(rev[[cc]])) rev[[cc]][.fm_blank(rev[[cc]])] <- NA
  rev$row_no <- seq_len(nrow(rev)) + 1L                       # Excel row number
  rev
}

# row flags used by the checks
.fm_qc_flags <- function(rev, note_cols, final_note_cols, unmatched_codes) {
  sf <- trimws(rev$select_final)
  mc <- suppressWarnings(as.integer(rev$match_code))
  has_final <- if (length(final_note_cols))
    .fm_any_filled(rev, final_note_cols) else TRUE
  list(sf = sf, mc = mc,
       is_sel = !is.na(sf) & sf == "1",
       is_man = !is.na(rev$row_type) & rev$row_type == "manual_entry",
       has_note = .fm_any_filled(rev, note_cols),
       has_final = rep_len(has_final, nrow(rev)),
       asked = !.fm_blank(rev$expert_question) |
         !.fm_blank(rev$expert_response),
       um = mc %in% unmatched_codes)
}

# match label, group and level, and the final reference code and name
# (manual code on manual rows; empty for unmatched)
.fm_qc_annotate <- function(rev, fl, groups) {
  codes <- fm_match_codes()
  rev$match_label <- codes$label[match(fl$mc, codes$code)]
  g <- .fm_assign_groups(rev$query_code, groups)
  rev$group <- g$group; rev$level <- g$level
  rev$final_ref_code <- ifelse(fl$is_man, rev$manual_ref_code, rev$ref_code)
  rev$final_ref_name <- ifelse(fl$is_man, rev$manual_ref_name, rev$ref_name)
  rev$final_ref_code[fl$um] <- NA; rev$final_ref_name[fl$um] <- NA
  rev
}

# reference codes: given, or from the reference-list sheet (NULL if none)
.fm_qc_ref_codes <- function(file, ref_codes, ref_list_sheet) {
  if (!is.null(ref_codes)) return(ref_codes)
  if (is.null(ref_list_sheet)) ref_list_sheet <- .fm_ref_list_sheet(file)
  if (is.null(ref_list_sheet)) return(NULL)
  as.character(openxlsx::read.xlsx(file, sheet = ref_list_sheet)[[1]])
}

# columns shown in the per-row checks
.fm_qc_show_cols <- function(rev) {
  c("row_no", "review_id", "query_code", "group", "level", "query_name",
    intersect("query_dish_name", names(rev)), "row_type", "ref_code",
    "ref_name", "select_final", "match_code", "match_label", "manual_ref_code",
    "manual_ref_name",
    intersect(c(setdiff(.fm_reviewer_cols,
                        c("select_final", "match_code", "manual_ref_code",
                          "manual_ref_name")),
                "round"), names(rev)))
}

.fm_qc_pick <- function(rev, k, cols) {
  d <- rev[k, cols, drop = FALSE]
  rownames(d) <- NULL
  d
}

# one row per query: group, level, name and number of selected rows
.fm_qc_query_status <- function(rev, is_sel) {
  qs <- unique(rev[, c("query_code", "group", "level", "query_name")])
  qs <- qs[!duplicated(qs$query_code), ]
  qs$n_selected <- as.integer(
    tapply(is_sel, rev$query_code, sum)[qs$query_code])
  qs$answered <- qs$n_selected > 0
  qs
}

# rows flagged by each per-row check
.fm_qc_masks <- function(rev, fl, st, ref_codes, note_codes,
                         optional_note_codes) {
  codes <- fm_match_codes()
  sel <- fl$is_sel; man <- fl$is_man; mc <- fl$mc
  has_ref <- !.fm_blank(rev$manual_ref_code)
  list(
    badsel = !is.na(fl$sf) & !fl$sf %in% c("0", "1"),
    code = sel & (is.na(mc) | !mc %in% codes$code | mc == 0),
    wp = rev$group %in% st$group[st$whole_and_parts] & sel,
    mnoref = sel & man & !has_ref & !fl$um,
    munk = if (is.null(ref_codes)) rep(FALSE, nrow(rev)) else
      sel & man & has_ref & !rev$manual_ref_code %in% ref_codes,
    munsel = !sel & has_ref,
    codens = !sel & !is.na(mc) & mc != 0,
    umcand = sel & !man & fl$um,
    note = sel & mc %in% note_codes & (!fl$has_note | !fl$has_final),
    expert = fl$asked & !fl$has_final,
    onote = sel & mc %in% optional_note_codes & !fl$has_note)
}

# queries of unanswered groups that have no selected row
.fm_qc_no_decision <- function(qs, st) {
  nd <- qs[qs$group %in% st$group[!st$answered] & !qs$answered, ]
  nd$group_status <- st$status[match(nd$group, st$group)]
  nd[, c("group", "group_status", "query_code", "level", "query_name")]
}

# rows of the rationale check, with the column `missing` saying what is missing
.fm_qc_rationale <- function(rn, fl, k_note) {
  rn$missing <- ifelse(fl$has_note[k_note], "final note", "reason")
  rn$missing[!fl$has_note[k_note] & !fl$has_final[k_note]] <-
    "reason and final note"
  first <- c("row_no", "review_id", "missing")
  rn[, c(first, setdiff(names(rn), first))]
}

# selected rows of the queries with more than one selected row
.fm_qc_multi <- function(rev, is_sel, nsel, cols) {
  mu <- .fm_qc_pick(rev, is_sel & rev$query_code %in% names(nsel)[nsel > 1],
                    cols)
  mu$n_selected <- as.integer(nsel[mu$query_code])
  first <- c("query_code", "n_selected")
  mu[, c(first, setdiff(names(mu), first))]
}

# columns added by hand, with the number of filled cells
.fm_qc_extra_cols <- function(rev, extra) {
  data.frame(column = extra,
             n_filled = vapply(extra, function(cc)
               sum(!.fm_blank(as.character(rev[[cc]]))), 1),
             stringsAsFactors = FALSE, row.names = NULL)
}

.fm_qc_summary <- function(rev, qs, st, fl, n_multi) {
  codes <- fm_match_codes()
  sel <- fl$is_sel
  cnt <- function(what, n) data.frame(item = what, n = as.integer(n),
                                      stringsAsFactors = FALSE)
  rbind(
    cnt("review rows", nrow(rev)),
    cnt("queries", nrow(qs)),
    cnt("groups", nrow(st)),
    cnt("groups answered", sum(st$answered)),
    cnt("groups partly answered", sum(st$status == "partly answered")),
    cnt("groups with no decision", sum(st$status == "no decision")),
    cnt("queries with one selected row", sum(qs$n_selected == 1)),
    cnt("queries with more than one selected row", n_multi),
    cnt("queries with no selected row", sum(qs$n_selected == 0)),
    cnt("selected rows", sum(sel)),
    cnt("selected candidate rows", sum(sel & !fl$is_man)),
    cnt("selected manual rows", sum(sel & fl$is_man)),
    do.call(rbind, lapply(codes$code[codes$code != 0], function(cd)
      cnt(paste0("selected rows with match_code ", cd, " (",
                 codes$label[codes$code == cd], ")"),
          sum(sel & fl$mc %in% cd)))))
}

# all tables shown by the checks; d$pick(k) gives the flagged rows
.fm_qc_tables <- function(rev, fl, qs, st, k, extra) {
  show <- .fm_qc_show_cols(rev)
  sel_cols <- c(show, "final_ref_code", "final_ref_name")
  nsel <- table(rev$query_code[fl$is_sel])
  list(pick = function(m) .fm_qc_pick(rev, m, show), k = k,
       nd = .fm_qc_no_decision(qs, st),
       rn = .fm_qc_rationale(.fm_qc_pick(rev, k$note, show), fl, k$note),
       mu = .fm_qc_multi(rev, fl$is_sel, nsel, sel_cols),
       selected = .fm_qc_pick(rev, fl$is_sel, sel_cols),
       xc = .fm_qc_extra_cols(rev, extra),
       smry = .fm_qc_summary(rev, qs, st, fl, sum(nsel > 1)))
}

# checks 1-5: summary, select_final and match_code, decisions and groups
.fm_qc_checks_entry <- function(d) {
  list(
    fm_qc_check(
      "review_summary",
      paste0("Counts of review rows, queries, groups, selections and ",
             "match codes."), d$smry,
      type = "summary", level = "info",
      action = paste0("Overview of the round; compare with the previous ",
                      "round.")),
    fm_qc_check(
      "review_select_invalid",
      paste0("Rows whose select_final is not blank, 0 or 1. One row per ",
             "review row (row_no = Excel row)."),
      d$pick(d$k$badsel), level = "stop",
      action = paste0("Must be empty: set select_final to 1 (chosen), 0 or ",
                      "blank.")),
    fm_qc_check(
      "review_code_invalid",
      paste0("Selected rows with a missing or unknown match_code, or code ",
             "0. One row per review row."),
      d$pick(d$k$code), level = "stop",
      action = paste0("Must be empty: give each selected row a match_code ",
                      "from the match_codes sheet.")),
    fm_qc_check(
      "review_no_decision",
      paste0("Queries of unanswered groups that have no selected row (a ",
             "group is answered by its whole-item row or by all its ",
             "parts). One row per query."),
      d$nd, level = "stop",
      action = paste0("Must be empty: select a row for each query, or the ",
                      "manual row with match_code 9 when nothing matches.")),
    fm_qc_check(
      "review_whole_and_parts",
      paste0("Groups answered both as a whole item and through some of ",
             "their parts. One row per selected row."),
      d$pick(d$k$wp), level = "review",
      action = paste0("Decide whether the item is answered as a whole or by ",
                      "its parts; keep one of the two.")))
}

# checks 6-10: manual rows and codes on rows that are not selected
.fm_qc_checks_manual <- function(d) {
  list(
    fm_qc_check(
      "review_manual_no_ref",
      paste0("Selected manual rows without manual_ref_code (match_code is ",
             "not unmatched). One row per review row."),
      d$pick(d$k$mnoref), level = "stop",
      action = paste0("Must be empty: give the reference code of the manual ",
                      "match, or use match_code 9.")),
    fm_qc_check(
      "review_manual_ref_unknown",
      paste0("Selected manual rows whose manual_ref_code is not in the ",
             "reference list. One row per review row."),
      d$pick(d$k$munk), level = "stop",
      action = paste0("Must be empty: correct the code (pick it from the ",
                      "reference list sheet).")),
    fm_qc_check(
      "review_manual_ref_unselected",
      paste0("Rows with a manual_ref_code that are not selected. One row ",
             "per review row."),
      d$pick(d$k$munsel), level = "review",
      action = "Forgot select_final = 1, or the code should be removed."),
    fm_qc_check(
      "review_code_not_selected",
      paste0("Rows with a match_code (other than 0) that are not selected. ",
             "One row per review row."),
      d$pick(d$k$codens), level = "review",
      action = "Forgot select_final = 1, or the code should be removed."),
    fm_qc_check(
      "review_unmatched_on_candidate",
      paste0("Candidate rows selected with an unmatched code (9); the ",
             "candidate is not used. One row per review row."),
      d$pick(d$k$umcand), level = "review",
      action = paste0("Check the intent: the candidate is dropped and the ",
                      "query counts as unmatched.")))
}

# checks 11-13: reasons and notes
.fm_qc_checks_notes <- function(d, note_codes, note_cols, final_note_cols,
                                optional_note_codes) {
  final_txt <- if (length(final_note_cols))
    paste0(" or without a final note (",
           paste(final_note_cols, collapse = " or "), ")") else ""
  list(
    fm_qc_check(
      "review_rationale_missing",
      paste0("Selected rows with match_code ",
             paste(note_codes, collapse = "/"), " without a reason (",
             paste(note_cols, collapse = " or "), ")", final_txt,
             "; column missing says which. One row per review row."),
      d$rn, level = "stop",
      action = paste0("Must be empty: write the assumption or the reason ",
                      "for the proxy, and the final note.")),
    fm_qc_check(
      "review_expert_no_final_note",
      paste0("Rows where an expert was asked (expert_question or ",
             "expert_response filled in) but there is no final note. One ",
             "row per review row."),
      d$pick(d$k$expert), level = "review",
      action = paste0("Close the expert exchange with a final_note (and ",
                      "final_reviewer, final_date).")),
    fm_qc_check(
      "review_unmatched_no_rationale",
      paste0("Selected rows with match_code ",
             paste(optional_note_codes, collapse = "/"),
             " and no rationale (optional). One row per review row."),
      d$pick(d$k$onote), level = "info",
      action = "Optional: add why no reference item fits."))
}

# checks 14-16: several selected rows, all decisions, added columns
.fm_qc_checks_result <- function(d) {
  list(
    fm_qc_check(
      "review_multi_selected",
      paste0("Queries with more than one selected row, with all their ",
             "selected rows. One row per selected row."),
      d$mu, level = "review",
      action = paste0("Team decision: keep one item, or keep several; then ",
                      "update the workbook. To keep ",
                      "several at consolidation, give them match_code 5 ",
                      "(or use allow_multi = TRUE).")),
    fm_qc_check(
      "review_selected_all",
      paste0("Every selected row with its final reference code (manual ",
             "code on manual rows; empty for unmatched) and rationale. One ",
             "row per selected row."),
      d$selected, level = "info",
      action = paste0("The decisions of this round, as they will be ",
                      "consolidated.")),
    fm_qc_check(
      "review_extra_columns",
      paste0("Columns of the review sheet that the package did not export ",
             "(added by hand), with the number of filled cells. One row ",
             "per column."),
      d$xc, level = "info",
      action = paste0("These columns stay in your file but are not carried ",
                      "into the decision log or the final list.")))
}

# number of rows in the checks that must be empty
.fm_qc_n_stop <- function(checks) {
  lv <- vapply(checks, `[[`, character(1), "level")
  sum(vapply(checks[lv == "stop"], function(k) nrow(k$data), numeric(1)))
}
