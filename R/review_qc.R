#' QC of a completed review workbook (run after every review round)
#'
#' Checks the reviewer input of a workbook written by [fm_review_export()]
#' before the decisions are consolidated, and returns the checks as
#' [fm_qc_check()] objects for [fm_write_qc()].
#'
#' A row is **selected** when `select_final = 1`. A query (`query_code`) is
#' answered when it has at least one selected row. With `groups`, queries
#' belong to a group (e.g. a diet item and its ingredients): a group with a
#' row of level `whole_level` is answered when that row is answered **or**
#' when all its other queries are; any other group is answered when all its
#' queries are.
#'
#' Checks (level in brackets; `stop` must have 0 rows before consolidation):
#' * `review_summary` (info): counts by row type, match code and status.
#' * `review_select_invalid` (stop): `select_final` other than blank, 0 or 1.
#' * `review_code_invalid` (stop): selected rows with a missing or unknown
#'   `match_code`, or code 0 (candidate not selected).
#' * `review_no_decision` (stop): queries of unanswered groups that have no
#'   selected row.
#' * `review_whole_and_parts` (review): groups answered both as a whole item
#'   and through some of their parts.
#' * `review_manual_no_ref` (stop): selected manual rows without
#'   `manual_ref_code`, unless the code is an unmatched code (9).
#' * `review_manual_ref_unknown` (stop): selected `manual_ref_code` not in
#'   the reference list (only with `ref_codes` or `ref_list_sheet`).
#' * `review_manual_ref_unselected` (review): `manual_ref_code` filled in on a
#'   row that is not selected.
#' * `review_code_not_selected` (review): `match_code` (other than 0) on a row
#'   that is not selected.
#' * `review_unmatched_on_candidate` (review): a candidate row selected with
#'   an unmatched code (9); the candidate is not used.
#' * `review_rationale_missing` (stop): selected rows with a code in
#'   `note_codes` (3 assumption, 4 proxy) and none of `note_cols` filled in.
#' * `review_unmatched_no_rationale` (info): selected rows with a code in
#'   `optional_note_codes` (9) and no rationale; optional.
#' * `review_multi_selected` (review): queries with more than one selected
#'   row, with all their selected rows, for a team decision (one item, or
#'   several, e.g. an average price).
#' * `review_selected_all` (info): every selected row with its final
#'   reference code (`final_ref_code`: the manual code on manual rows, empty
#'   for unmatched codes) and rationale.
#'
#' @param file Path of the reviewed workbook (sheet `review`).
#' @param groups Optional data frame with columns `code` (query code),
#'   `group` and `level`; queries not listed form their own group.
#' @param ref_codes Optional vector of valid reference codes for
#'   `manual_ref_code`.
#' @param ref_list_sheet Optional sheet of the workbook whose first column
#'   holds the valid reference codes (used when `ref_codes` is `NULL`).
#' @param whole_level Level of the row that answers the whole group.
#' @param note_codes Match codes that need a rationale.
#' @param optional_note_codes Match codes whose missing rationale is only
#'   listed.
#' @param unmatched_codes Match codes meaning "no match" (no reference code).
#' @param note_cols Columns that count as a rationale.
#' @return A list: `checks` (list of [fm_qc_check()] objects), `selected`
#'   (the `review_selected_all` rows), `status` (one row per group) and
#'   `n_stop` (number of stop-level rows).
#' @seealso [fm_review_import()] to consolidate the decisions afterwards.
#' @export
#' @examples
#' \dontrun{
#' qc <- fm_review_qc("review_round1.xlsx", ref_list_sheet = "fe_list")
#' fm_write_qc(qc$checks, "review_qc.xlsx")
#' }
fm_review_qc <- function(file, groups = NULL, ref_codes = NULL, ref_list_sheet = NULL,
                         whole_level = "whole_item", note_codes = c(3, 4),
                         optional_note_codes = 9, unmatched_codes = 9,
                         note_cols = c("comment", "assumption_note")) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) stop("Package 'openxlsx' is needed.", call. = FALSE)
  rev <- openxlsx::read.xlsx(file, sheet = "review", detectDates = FALSE)
  need <- c("review_id", "row_type", "query_name", "ref_code", "ref_name", "select_final", "match_code")
  miss <- setdiff(need, names(rev))
  if (length(miss)) stop("Not a foodmatchr review sheet; missing: ", paste(miss, collapse = ", "), call. = FALSE)
  if (!"query_code" %in% names(rev)) rev$query_code <- sub("[|][^|]*$", "", as.character(rev$review_id))
  for (cc in setdiff(c(.fm_reviewer_cols, "round"), names(rev))) rev[[cc]] <- NA
  for (cc in names(rev)) if (!is.numeric(rev[[cc]]) || cc %in% c("select_final", "match_code"))
    rev[[cc]] <- as.character(rev[[cc]])
  blank <- function(v) is.na(v) | trimws(v) == ""
  for (cc in names(rev)) if (is.character(rev[[cc]])) rev[[cc]][blank(rev[[cc]])] <- NA
  rev$row_no <- seq_len(nrow(rev)) + 1L                       # Excel row number
  codes <- fm_match_codes()
  sf <- trimws(rev$select_final)
  mc <- suppressWarnings(as.integer(rev$match_code))
  rev$match_label <- codes$label[match(mc, codes$code)]

  # groups
  if (is.null(groups)) groups <- data.frame(code = character(0), group = character(0), level = character(0))
  if (!all(c("code", "group", "level") %in% names(groups)))
    stop("`groups` needs columns code, group and level.", call. = FALSE)
  gi <- match(rev$query_code, as.character(groups$code))
  rev$group <- ifelse(is.na(gi), rev$query_code, as.character(groups$group[gi]))
  rev$level <- if (any(!is.na(gi))) as.character(groups$level[gi]) else NA_character_
  if (is.null(ref_codes) && !is.null(ref_list_sheet))
    ref_codes <- as.character(openxlsx::read.xlsx(file, sheet = ref_list_sheet)[[1]])

  is_sel <- !is.na(sf) & sf == "1"
  is_man <- !is.na(rev$row_type) & rev$row_type == "manual_entry"
  has_note <- Reduce(`|`, lapply(intersect(note_cols, names(rev)), function(cc) !blank(rev[[cc]])), FALSE)
  rev$final_ref_code <- ifelse(is_man, rev$manual_ref_code, rev$ref_code)
  rev$final_ref_name <- ifelse(is_man, rev$manual_ref_name, rev$ref_name)
  um <- mc %in% unmatched_codes
  rev$final_ref_code[um] <- NA; rev$final_ref_name[um] <- NA

  show <- c("row_no", "review_id", "query_code", "group", "level", "query_name",
            intersect("query_dish_name", names(rev)), "row_type", "ref_code", "ref_name",
            "select_final", "match_code", "match_label", "manual_ref_code", "manual_ref_name",
            intersect(c("form_gap_note", "assumption_note", "comment", "expert_question",
                        "expert_response", "reviewer", "review_date", "round"), names(rev)))
  pick <- function(k, cols = show) { d <- rev[k, cols, drop = FALSE]; rownames(d) <- NULL; d }

  # query and group status
  qs <- unique(rev[, c("query_code", "group", "level", "query_name")])
  qs <- qs[!duplicated(qs$query_code), ]
  qs$n_selected <- as.integer(tapply(is_sel, rev$query_code, sum)[qs$query_code])
  qs$answered <- qs$n_selected > 0
  st <- do.call(rbind, lapply(split(qs, factor(qs$group, levels = unique(qs$group))), function(g) {
    w <- !is.na(g$level) & g$level == whole_level
    p <- g[!w, ]
    whole_ok <- any(w) && any(g$answered[w])
    parts_ok <- nrow(p) > 0 && all(p$answered)
    data.frame(group = g$group[1], n_queries = nrow(g), has_whole = any(w), whole_answered = whole_ok,
               n_parts = nrow(p), n_parts_answered = sum(p$answered),
               answered = if (any(w)) whole_ok || parts_ok else all(g$answered),
               whole_and_parts = whole_ok && any(p$answered), stringsAsFactors = FALSE)
  }))
  rownames(st) <- NULL
  st$status <- ifelse(st$answered, ifelse(st$whole_and_parts, "answered (whole item and parts)", "answered"),
                      ifelse(st$whole_answered | st$n_parts_answered > 0, "partly answered", "no decision"))

  # checks
  k_badsel <- !is.na(sf) & !sf %in% c("0", "1")
  k_code <- is_sel & (is.na(mc) | !mc %in% codes$code | mc %in% 0)
  open_g <- st$group[!st$answered]
  nd <- qs[qs$group %in% open_g & !qs$answered, ]
  nd$group_status <- st$status[match(nd$group, st$group)]
  nd <- nd[, c("group", "group_status", "query_code", "level", "query_name")]
  wp <- rev$group %in% st$group[st$whole_and_parts] & is_sel
  k_mnoref <- is_sel & is_man & blank(rev$manual_ref_code) & !um
  k_munk <- if (is.null(ref_codes)) rep(FALSE, nrow(rev)) else
    is_sel & is_man & !blank(rev$manual_ref_code) & !rev$manual_ref_code %in% ref_codes
  k_munsel <- !is_sel & !blank(rev$manual_ref_code)
  k_codens <- !is_sel & !is.na(mc) & mc != 0
  k_umcand <- is_sel & !is_man & um
  k_note <- is_sel & mc %in% note_codes & !has_note
  k_onote <- is_sel & mc %in% optional_note_codes & !has_note
  nsel <- table(rev$query_code[is_sel])
  multi <- names(nsel)[nsel > 1]
  k_multi <- is_sel & rev$query_code %in% multi
  sel_cols <- c(show, "final_ref_code", "final_ref_name")
  selected <- pick(is_sel, sel_cols)
  mu <- pick(k_multi, sel_cols)
  mu$n_selected <- as.integer(nsel[mu$query_code])
  mu <- mu[, c("query_code", "n_selected", setdiff(names(mu), c("query_code", "n_selected")))]

  cnt <- function(what, n) data.frame(item = what, n = as.integer(n), stringsAsFactors = FALSE)
  smry <- rbind(
    cnt("review rows", nrow(rev)),
    cnt("queries", nrow(qs)),
    cnt("groups", nrow(st)),
    cnt("groups answered", sum(st$answered)),
    cnt("groups partly answered", sum(st$status == "partly answered")),
    cnt("groups with no decision", sum(st$status == "no decision")),
    cnt("queries with one selected row", sum(qs$n_selected == 1)),
    cnt("queries with more than one selected row", length(multi)),
    cnt("queries with no selected row", sum(qs$n_selected == 0)),
    cnt("selected rows", sum(is_sel)),
    cnt("selected candidate rows", sum(is_sel & !is_man)),
    cnt("selected manual rows", sum(is_sel & is_man)),
    do.call(rbind, lapply(codes$code[codes$code != 0], function(cd)
      cnt(paste0("selected rows with match_code ", cd, " (", codes$label[codes$code == cd], ")"),
          sum(is_sel & mc %in% cd)))))

  ck <- function(...) fm_qc_check(...)
  checks <- list(
    ck("review_summary", "Counts of review rows, queries, groups, selections and match codes.", smry,
       type = "summary", level = "info", action = "Overview of the round; compare with the previous round."),
    ck("review_select_invalid", "Rows whose select_final is not blank, 0 or 1. One row per review row (row_no = Excel row).",
       pick(k_badsel), level = "stop", action = "Must be empty: set select_final to 1 (chosen), 0 or blank."),
    ck("review_code_invalid", "Selected rows with a missing or unknown match_code, or code 0. One row per review row.",
       pick(k_code), level = "stop", action = "Must be empty: give each selected row a match_code from the match_codes sheet."),
    ck("review_no_decision", "Queries of unanswered groups that have no selected row (a group is answered by its whole-item row or by all its parts). One row per query.",
       nd, level = "stop", action = "Must be empty: select a row for each query, or the manual row with match_code 9 when nothing matches."),
    ck("review_whole_and_parts", "Groups answered both as a whole item and through some of their parts. One row per selected row.",
       pick(wp), level = "review", action = "Decide whether the item is priced as a whole or by its parts; keep one of the two."),
    ck("review_manual_no_ref", "Selected manual rows without manual_ref_code (match_code is not unmatched). One row per review row.",
       pick(k_mnoref), level = "stop", action = "Must be empty: give the reference code of the manual match, or use match_code 9."),
    ck("review_manual_ref_unknown", "Selected manual rows whose manual_ref_code is not in the reference list. One row per review row.",
       pick(k_munk), level = "stop", action = "Must be empty: correct the code (pick it from the reference list sheet)."),
    ck("review_manual_ref_unselected", "Rows with a manual_ref_code that are not selected. One row per review row.",
       pick(k_munsel), level = "review", action = "Forgot select_final = 1, or the code should be removed."),
    ck("review_code_not_selected", "Rows with a match_code (other than 0) that are not selected. One row per review row.",
       pick(k_codens), level = "review", action = "Forgot select_final = 1, or the code should be removed."),
    ck("review_unmatched_on_candidate", "Candidate rows selected with an unmatched code (9); the candidate is not used. One row per review row.",
       pick(k_umcand), level = "review", action = "Check the intent: the candidate is dropped and the query counts as unmatched."),
    ck("review_rationale_missing", paste0("Selected rows with match_code ", paste(note_codes, collapse = "/"),
       " and no rationale (", paste(note_cols, collapse = " or "), "). One row per review row."),
       pick(k_note), level = "stop", action = "Must be empty: write the assumption or the reason for the proxy."),
    ck("review_unmatched_no_rationale", paste0("Selected rows with match_code ", paste(optional_note_codes, collapse = "/"),
       " and no rationale (optional). One row per review row."),
       pick(k_onote), level = "info", action = "Optional: add why no FE food fits."),
    ck("review_multi_selected", "Queries with more than one selected row, with all their selected rows. One row per selected row.",
       mu, level = "review", action = "Team decision: keep one item, or keep several (e.g. average price); then update the workbook."),
    ck("review_selected_all", "Every selected row with its final reference code (manual code on manual rows; empty for unmatched) and rationale. One row per selected row.",
       selected, level = "info", action = "The decisions of this round, as they will be consolidated."))
  lv <- vapply(checks, `[[`, character(1), "level")
  n_stop <- sum(vapply(checks[lv == "stop"], function(k) nrow(k$data), numeric(1)))
  list(checks = checks, selected = selected, status = st, n_stop = n_stop)
}
