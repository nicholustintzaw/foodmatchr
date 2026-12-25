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
#' Reviewer names and dates (`reviewer`, `review_date`, `final_reviewer`,
#' `final_date`) are optional and kept as text in any form; they are never
#' checked.
#'
#' A sheet without the key columns (`review_id`, `select_final`, ...) stops
#' with "Not a foodmatchr review sheet; missing: ...". A workbook written by
#' an older version is still read: reviewer columns it does not have are
#' treated as empty, with a message naming them (columns removed with `drop`
#' at export are not reported). A workbook written by a newer foodmatchr gives
#' a message to update the package.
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
#'   `note_codes` (3 assumption, 4 proxy) without a reason (none of
#'   `note_cols`) or without a final note (`final_note_cols`); column
#'   `missing` says which.
#' * `review_expert_no_final_note` (review): rows where an expert was asked
#'   (`expert_question` or `expert_response` filled in) but no final note
#'   closes the exchange.
#' * `review_unmatched_no_rationale` (info): selected rows with a code in
#'   `optional_note_codes` (9) and no rationale; optional.
#' * `review_multi_selected` (review): queries with more than one selected
#'   row, with all their selected rows, for a team decision (one item, or
#'   several, e.g. an average price).
#' * `review_selected_all` (info): every selected row with its final
#'   reference code (`final_ref_code`: the manual code on manual rows, empty
#'   for unmatched codes) and rationale.
#' * `review_extra_columns` (info): columns of the review sheet that the
#'   package did not export (added by hand); they stay in the file but are
#'   not used by [fm_review_import()] or [fm_review_consolidate()]. The
#'   exported columns are read from the `settings` sheet (`review_columns`);
#'   for older workbooks, from the known column names.
#'
#' @param file Path of the reviewed workbook (sheet `review`).
#' @param groups Optional data frame with columns `code` (query code),
#'   `group` and `level`; queries not listed form their own group.
#' @param ref_codes Optional vector of valid reference codes for
#'   `manual_ref_code`.
#' @param ref_list_sheet Optional sheet of the workbook whose first column
#'   holds the valid reference codes (used when `ref_codes` is `NULL`). When
#'   `NULL`, the sheet named in the workbook's `settings` sheet
#'   (`reference_list_sheet`, written by [fm_review_export()]) is used, if any.
#' @param whole_level Level of the row that answers the whole group.
#' @param note_codes Match codes that need a rationale.
#' @param optional_note_codes Match codes whose missing rationale is only
#'   listed.
#' @param unmatched_codes Match codes meaning "no match" (no reference code).
#' @param note_cols Columns that count as a reason (any one of them).
#' @param final_note_cols Columns that count as the final note, also
#'   needed for `note_codes` (any one of them); `NULL` to not require it.
#' @return A list of class `fm_review_qc`: `checks` (list of [fm_qc_check()]
#'   objects), `selected` (the `review_selected_all` rows), `status` (one row
#'   per group) and `n_stop` (number of stop-level rows). Printing it shows
#'   the counts, the stop- and review-level checks with rows, and what to do
#'   next.
#' @seealso [fm_review_consolidate()] to build the final decisions once the
#'   stop-level checks are empty.
#' @export
#' @examples
#' if (requireNamespace("openxlsx", quietly = TRUE)) {
#'   ex <- function(f) read.csv(system.file("extdata", "examples", f,
#'                                          package = "foodmatchr"),
#'                              colClasses = "character")
#'   q <- fm_facets(ex("example_diet.csv"), code = "code", name = "name_en",
#'                  source = "diet")
#'   r <- fm_facets(ex("example_reference.csv"), code = "code",
#'                  name = "name_en", source = "reference")
#'   m <- fm_match(q, r, identity_min = 0.3, k = 3)
#'   f <- file.path(tempdir(), "review_round1.xlsx")
#'   fm_review_export(m, f, overwrite = TRUE)
#'
#'   # a reviewer's decisions (set in code here): two clean decisions, and one
#'   # code 3 (assumption) without a reason or final note, which QC must stop
#'   x <- openxlsx::read.xlsx(f, sheet = "review")
#'   i <- match(c("D001|r1", "D002|r1", "D003|r1"), x$review_id)
#'   x$select_final[i] <- 1
#'   x$match_code[i] <- c(1, 1, 3)
#'   wb <- openxlsx::loadWorkbook(f)
#'   openxlsx::writeData(wb, "review", x)
#'   openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
#'
#'   qc <- fm_review_qc(f)
#'   # one row per check: level and number of rows (stop checks need 0 rows)
#'   print(data.frame(check = vapply(qc$checks, `[[`, "", "name"),
#'                    level = vapply(qc$checks, `[[`, "", "level"),
#'                    n_rows = vapply(qc$checks, function(k) nrow(k$data), 0L)))
#'   # stop: 7 items are still open (in a first round they go to the next
#'   # round), and the code-3 decision has no reason and no final note
#'   names(qc$checks) <- vapply(qc$checks, `[[`, "", "name")
#'   rationale <- qc$checks$review_rationale_missing$data
#'   print(rationale[, c("missing", "review_id", "query_name", "match_code")])
#'   # the QC workbook for the reviewer: a summary sheet and one sheet per check
#'   fm_write_qc(qc$checks, file.path(tempdir(), "review_qc_round1.xlsx"))
#' }
fm_review_qc <- function(file, groups = NULL, ref_codes = NULL,
                         ref_list_sheet = NULL,
                         whole_level = "whole_item", note_codes = c(3, 4),
                         optional_note_codes = 9, unmatched_codes = 9,
                         note_cols = c("comment", "assumption_note"),
                         final_note_cols = "final_note") {
  if (!requireNamespace("openxlsx", quietly = TRUE))
    stop("Package 'openxlsx' is needed.", call. = FALSE)
  rev <- openxlsx::read.xlsx(file, sheet = "review", detectDates = FALSE)
  extra <- setdiff(names(rev), .fm_exported_cols(file, names(rev)))
  .fm_check_review_sheet(rev, file, "fm_review_qc()")
  if (!"query_code" %in% names(rev))
    rev$query_code <- sub("[|][^|]*$", "", as.character(rev$review_id))
  for (cc in setdiff(c(.fm_reviewer_cols, "round"), names(rev))) rev[[cc]] <- NA
  for (cc in names(rev)) if (!is.numeric(rev[[cc]]) ||
                             cc %in% c("select_final", "match_code"))
    rev[[cc]] <- as.character(rev[[cc]])
  blank <- function(v) is.na(v) | trimws(v) == ""
  for (cc in names(rev))
    if (is.character(rev[[cc]])) rev[[cc]][blank(rev[[cc]])] <- NA
  rev$row_no <- seq_len(nrow(rev)) + 1L                       # Excel row number
  codes <- fm_match_codes()
  sf <- trimws(rev$select_final)
  mc <- suppressWarnings(as.integer(rev$match_code))
  rev$match_label <- codes$label[match(mc, codes$code)]

  # groups
  g <- .fm_assign_groups(rev$query_code, groups)
  rev$group <- g$group; rev$level <- g$level
  if (is.null(ref_codes) && is.null(ref_list_sheet))
    ref_list_sheet <- .fm_ref_list_sheet(file)
  if (is.null(ref_codes) && !is.null(ref_list_sheet))
    ref_codes <- as.character(
      openxlsx::read.xlsx(file, sheet = ref_list_sheet)[[1]])

  is_sel <- !is.na(sf) & sf == "1"
  is_man <- !is.na(rev$row_type) & rev$row_type == "manual_entry"
  has_note <- Reduce(`|`, lapply(intersect(note_cols, names(rev)),
                                 function(cc) !blank(rev[[cc]])), FALSE)
  has_final <- if (length(final_note_cols)) Reduce(`|`,
    lapply(intersect(final_note_cols, names(rev)),
           function(cc) !blank(rev[[cc]])), FALSE) else TRUE
  has_final <- rep_len(has_final, nrow(rev))
  asked <- !blank(rev$expert_question) | !blank(rev$expert_response)
  rev$final_ref_code <- ifelse(is_man, rev$manual_ref_code, rev$ref_code)
  rev$final_ref_name <- ifelse(is_man, rev$manual_ref_name, rev$ref_name)
  um <- mc %in% unmatched_codes
  rev$final_ref_code[um] <- NA; rev$final_ref_name[um] <- NA

  show <- c("row_no", "review_id", "query_code", "group", "level",
            "query_name",
            intersect("query_dish_name", names(rev)), "row_type", "ref_code",
            "ref_name",
            "select_final", "match_code", "match_label", "manual_ref_code",
            "manual_ref_name",
            intersect(c(setdiff(.fm_reviewer_cols,
                                c("select_final", "match_code",
                                  "manual_ref_code", "manual_ref_name")),
                        "round"), names(rev)))
  pick <- function(k, cols = show) {
    d <- rev[k, cols, drop = FALSE]; rownames(d) <- NULL; d
  }

  # query and group status
  qs <- unique(rev[, c("query_code", "group", "level", "query_name")])
  qs <- qs[!duplicated(qs$query_code), ]
  qs$n_selected <- as.integer(
    tapply(is_sel, rev$query_code, sum)[qs$query_code])
  qs$answered <- qs$n_selected > 0
  st <- .fm_group_status(qs, whole_level)

  # checks
  k_badsel <- !is.na(sf) & !sf %in% c("0", "1")
  k_code <- is_sel & (is.na(mc) | !mc %in% codes$code | mc == 0)
  open_g <- st$group[!st$answered]
  nd <- qs[qs$group %in% open_g & !qs$answered, ]
  nd$group_status <- st$status[match(nd$group, st$group)]
  nd <- nd[, c("group", "group_status", "query_code", "level", "query_name")]
  wp <- rev$group %in% st$group[st$whole_and_parts] & is_sel
  k_mnoref <- is_sel & is_man & blank(rev$manual_ref_code) & !um
  k_munk <- if (is.null(ref_codes)) rep(FALSE, nrow(rev)) else
    is_sel & is_man & !blank(rev$manual_ref_code) &
      !rev$manual_ref_code %in% ref_codes
  k_munsel <- !is_sel & !blank(rev$manual_ref_code)
  k_codens <- !is_sel & !is.na(mc) & mc != 0
  k_umcand <- is_sel & !is_man & um
  k_note <- is_sel & mc %in% note_codes & (!has_note | !has_final)
  rn <- pick(k_note)
  rn$missing <- ifelse(has_note[k_note], "final note", "reason")
  rn$missing[!has_note[k_note] & !has_final[k_note]] <- "reason and final note"
  rn <- rn[, c("row_no", "review_id", "missing",
               setdiff(names(rn), c("row_no", "review_id", "missing")))]
  k_expert <- asked & !has_final
  xc <- data.frame(column = extra,
                   n_filled = vapply(extra, function(cc)
                     sum(!blank(as.character(rev[[cc]]))), 1),
                   stringsAsFactors = FALSE, row.names = NULL)
  k_onote <- is_sel & mc %in% optional_note_codes & !has_note
  nsel <- table(rev$query_code[is_sel])
  multi <- names(nsel)[nsel > 1]
  k_multi <- is_sel & rev$query_code %in% multi
  sel_cols <- c(show, "final_ref_code", "final_ref_name")
  selected <- pick(is_sel, sel_cols)
  mu <- pick(k_multi, sel_cols)
  mu$n_selected <- as.integer(nsel[mu$query_code])
  mu <- mu[, c("query_code", "n_selected",
               setdiff(names(mu), c("query_code", "n_selected")))]

  cnt <- function(what, n) data.frame(item = what, n = as.integer(n),
                                      stringsAsFactors = FALSE)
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
      cnt(paste0("selected rows with match_code ", cd, " (",
                 codes$label[codes$code == cd], ")"),
          sum(is_sel & mc %in% cd)))))

  ck <- function(...) fm_qc_check(...)
  checks <- list(
    ck("review_summary",
       paste0("Counts of review rows, queries, groups, selections and ",
              "match codes."), smry,
       type = "summary", level = "info",
       action = paste0("Overview of the round; compare with the previous ",
                       "round.")),
    ck("review_select_invalid",
       paste0("Rows whose select_final is not blank, 0 or 1. One row per ",
              "review row (row_no = Excel row)."),
       pick(k_badsel), level = "stop",
       action = paste0("Must be empty: set select_final to 1 (chosen), 0 or ",
                       "blank.")),
    ck("review_code_invalid",
       paste0("Selected rows with a missing or unknown match_code, or code ",
              "0. One row per review row."),
       pick(k_code), level = "stop",
       action = paste0("Must be empty: give each selected row a match_code ",
                       "from the match_codes sheet.")),
    ck("review_no_decision",
       paste0("Queries of unanswered groups that have no selected row (a ",
              "group is answered by its whole-item row or by all its ",
              "parts). One row per query."),
       nd, level = "stop",
       action = paste0("Must be empty: select a row for each query, or the ",
                       "manual row with match_code 9 when nothing matches.")),
    ck("review_whole_and_parts",
       paste0("Groups answered both as a whole item and through some of ",
              "their parts. One row per selected row."),
       pick(wp), level = "review",
       action = paste0("Decide whether the item is priced as a whole or by ",
                       "its parts; keep one of the two.")),
    ck("review_manual_no_ref",
       paste0("Selected manual rows without manual_ref_code (match_code is ",
              "not unmatched). One row per review row."),
       pick(k_mnoref), level = "stop",
       action = paste0("Must be empty: give the reference code of the manual ",
                       "match, or use match_code 9.")),
    ck("review_manual_ref_unknown",
       paste0("Selected manual rows whose manual_ref_code is not in the ",
              "reference list. One row per review row."),
       pick(k_munk), level = "stop",
       action = paste0("Must be empty: correct the code (pick it from the ",
                       "reference list sheet).")),
    ck("review_manual_ref_unselected",
       paste0("Rows with a manual_ref_code that are not selected. One row ",
              "per review row."),
       pick(k_munsel), level = "review",
       action = "Forgot select_final = 1, or the code should be removed."),
    ck("review_code_not_selected",
       paste0("Rows with a match_code (other than 0) that are not selected. ",
              "One row per review row."),
       pick(k_codens), level = "review",
       action = "Forgot select_final = 1, or the code should be removed."),
    ck("review_unmatched_on_candidate",
       paste0("Candidate rows selected with an unmatched code (9); the ",
              "candidate is not used. One row per review row."),
       pick(k_umcand), level = "review",
       action = paste0("Check the intent: the candidate is dropped and the ",
                       "query counts as unmatched.")),
    ck("review_rationale_missing",
       paste0("Selected rows with match_code ",
              paste(note_codes, collapse = "/"),
              " without a reason (", paste(note_cols, collapse = " or "), ")",
              if (length(final_note_cols))
                paste0(" or without a final note (",
                       paste(final_note_cols, collapse = " or "), ")")
              else "",
              "; column missing says which. One row per review row."),
       rn, level = "stop",
       action = paste0("Must be empty: write the assumption or the reason ",
                       "for the proxy, and the final note.")),
    ck("review_expert_no_final_note",
       paste0("Rows where an expert was asked (expert_question or ",
              "expert_response filled in) but there is no final note. One ",
              "row per review row."),
       pick(k_expert), level = "review",
       action = paste0("Close the expert exchange with a final_note (and ",
                       "final_reviewer, final_date).")),
    ck("review_unmatched_no_rationale",
       paste0("Selected rows with match_code ",
              paste(optional_note_codes, collapse = "/"),
              " and no rationale (optional). One row per review row."),
       pick(k_onote), level = "info",
       action = "Optional: add why no reference item fits."),
    ck("review_multi_selected",
       paste0("Queries with more than one selected row, with all their ",
              "selected rows. One row per selected row."),
       mu, level = "review",
       action = paste0("Team decision: keep one item, or keep several (e.g. ",
                       "average price); then update the workbook. To keep ",
                       "several at consolidation, give them match_code 5 ",
                       "(or use allow_multi = TRUE).")),
    ck("review_selected_all",
       paste0("Every selected row with its final reference code (manual ",
              "code on manual rows; empty for unmatched) and rationale. One ",
              "row per selected row."),
       selected, level = "info",
       action = paste0("The decisions of this round, as they will be ",
                       "consolidated.")),
    ck("review_extra_columns",
       paste0("Columns of the review sheet that the package did not export ",
              "(added by hand), with the number of filled cells. One row ",
              "per column."),
       xc, level = "info",
       action = paste0("These columns stay in your file but are not carried ",
                       "into the decision log or the final list.")))
  lv <- vapply(checks, `[[`, character(1), "level")
  n_stop <- sum(vapply(checks[lv == "stop"], function(k) nrow(k$data),
                       numeric(1)))
  structure(list(checks = checks, selected = selected, status = st,
                 n_stop = n_stop), class = "fm_review_qc")
}

#' Consolidate the reviewed workbooks of all rounds into the final decisions
#'
#' Run when the review is finished (after [fm_review_qc()] shows no stop-level
#' rows). Imports the `select_final = 1` rows of every round, in order, with
#' [fm_review_import()] into one decision log, keeps the latest decision per
#' query ([fm_current_decisions()]) and checks that every group is answered
#' across the rounds (a later round holds only the queries left open before).
#'
#' With `check = TRUE` (default) each workbook is first checked with
#' [fm_review_qc()]; the function stops if any workbook has stop-level rows
#' other than open queries, or if a group is still unanswered after the last
#' round (`require_complete = TRUE`). Nothing is written in that case.
#'
#' At this final stage a query may have several selected rows only when the
#' reviewer gave all of them `match_code` 5 (multiple match); otherwise the
#' function stops with the import errors (`allow_multi = FALSE`, default).
#' Set `allow_multi = TRUE` to keep several selected rows with any code, e.g.
#' several reference items whose values are averaged after a team decision.
#' `n_ref_items` gives the number of reference items per query. Unmatched
#' decisions (code 9) have an empty `ref_code`.
#'
#' @param files Reviewed workbooks, one per round, in round order.
#' @param groups,ref_codes,ref_list_sheet,whole_level As in [fm_review_qc()].
#' @param reference_version Label of the reference list version, kept in the
#'   log.
#' @param allow_multi Keep several selected rows per query with any match
#'   code (see above). Default `FALSE`: only with `match_code` 5.
#' @param check Run [fm_review_qc()] on each workbook first.
#' @param require_complete Stop when a group is unanswered after the last round.
#' @param log_file Optional CSV path for the decision log.
#' @return A list of class `fm_review_consolidate`: `decisions` (one row per
#'   query x chosen reference item, with `group`, `level` and `n_ref_items`),
#'   `log` (all imported rows, all rounds), `status` (one row per group,
#'   across rounds) and `report` (the import report of each round, with a
#'   `source_file` column). Printing it shows the counts and the match codes.
#' @export
#' @examples
#' if (requireNamespace("openxlsx", quietly = TRUE)) {
#'   ex <- function(f) read.csv(system.file("extdata", "examples", f,
#'                                          package = "foodmatchr"),
#'                              colClasses = "character")
#'   q <- fm_facets(ex("example_diet.csv"), code = "code", name = "name_en",
#'                  source = "diet")
#'   r <- fm_facets(ex("example_reference.csv"), code = "code",
#'                  name = "name_en", source = "reference")
#'   m <- fm_match(q, r, identity_min = 0.3, k = 3)
#'   f <- file.path(tempdir(), "review_round1.xlsx")
#'   fm_review_export(m, f, overwrite = TRUE)
#'
#'   # a finished review (set in code here): every query item answered with its
#'   # rank-1 candidate; one is an assumption (code 3) with its reason and
#'   # final note
#'   x <- openxlsx::read.xlsx(f, sheet = "review")
#'   i <- which(grepl("[|]r1$", x$review_id))
#'   x$select_final[i] <- 1
#'   x$match_code[i] <- 1
#'   j <- match("D001|r1", x$review_id)
#'   x$match_code[j] <- 3
#'   x$assumption_note[j] <- "Salt not stated in the reference; plain rice used"
#'   x$final_note[j] <- "Agreed: rice, salt ignored"
#'   wb <- openxlsx::loadWorkbook(f)
#'   openxlsx::writeData(wb, "review", x)
#'   openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
#'
#'   # checks every round's workbook again, then keeps the latest decision per
#'   # item
#'   fin <- fm_review_consolidate(f, log_file = file.path(tempdir(),
#'                                                        "decision_log.csv"))
#'   print(head(fin$decisions[, c("query_code", "query_name", "ref_code",
#'                                "ref_name",
#'                                "match_code", "final_note")]))
#' }
fm_review_consolidate <- function(files, groups = NULL, ref_codes = NULL,
                                  ref_list_sheet = NULL,
                                  whole_level = "whole_item",
                                  reference_version = NA_character_,
                                  allow_multi = FALSE, check = TRUE,
                                  require_complete = TRUE,
                                  log_file = NULL) {
  if (!requireNamespace("openxlsx", quietly = TRUE))
    stop("Package 'openxlsx' is needed.", call. = FALSE)
  miss <- files[!file.exists(files)]
  if (length(miss)) stop("Workbook not found: ", toString(miss), call. = FALSE)
  if (check) for (f in files) {
    q <- fm_review_qc(f, groups = groups, ref_codes = ref_codes,
                      ref_list_sheet = ref_list_sheet,
                      whole_level = whole_level)
    stop_rows <- vapply(q$checks, function(k)
      if (k$level == "stop" && k$name != "review_no_decision")
        nrow(k$data) else 0, numeric(1))
    if (sum(stop_rows) > 0) {
      nm <- vapply(q$checks, `[[`, character(1), "name")[stop_rows > 0]
      stop(basename(f), ": ", sum(stop_rows), " stop-level rows (",
           toString(nm),
           "). Run fm_review_qc(), fix the workbook and rerun.", call. = FALSE)
    }
  }
  log <- NULL; rep <- list(); all_q <- NULL
  for (f in files) {
    imp <- suppressMessages(fm_review_import(f, decision_log = log,
                                             reference_version =
                                               reference_version,
                                             allow_multi = allow_multi))
    if (any(imp$report$status == "error"))
      stop(basename(f), ": import errors (",
           paste(unique(imp$report$reason[imp$report$status == "error"]),
                 collapse = "; "),
           ")", call. = FALSE)
    log <- imp$log
    rep[[f]] <- cbind(imp$report, source_file = basename(f))
    rv <- openxlsx::read.xlsx(f, sheet = "review", detectDates = FALSE)
    qc <- if ("query_code" %in% names(rv)) as.character(rv$query_code) else
      sub("[|][^|]*$", "", as.character(rv$review_id))
    all_q <- rbind(all_q, data.frame(query_code = qc,
                                     query_name = as.character(rv$query_name),
                                     stringsAsFactors = FALSE))
  }
  report <- do.call(rbind, rep); rownames(report) <- NULL
  dec <- if (is.null(log)) NULL else fm_current_decisions(log)
  if (is.null(dec) || !nrow(dec))
    stop("No decisions to consolidate.", call. = FALSE)

  qs <- all_q[!duplicated(all_q$query_code), ]
  g <- .fm_assign_groups(qs$query_code, groups)
  qs$group <- g$group; qs$level <- g$level
  qs$n_selected <- as.integer(
    table(factor(dec$query_code, levels = qs$query_code))[qs$query_code])
  qs$answered <- qs$n_selected > 0
  st <- .fm_group_status(qs, whole_level)
  open <- st$group[!st$answered]
  if (require_complete && length(open))
    stop(length(open), " group(s) still unanswered after the last round, e.g. ",
         toString(utils::head(open, 5)), ". Run another review round.",
         call. = FALSE)

  gd <- .fm_assign_groups(dec$query_code, groups)
  dec$group <- gd$group; dec$level <- gd$level
  dec$n_ref_items <- as.integer(table(dec$query_code)[dec$query_code])
  dec$status <- NULL
  first <- c("query_code", "group", "level", "query_name", "ref_code",
             "ref_name", "match_code",
             "match_label", "n_ref_items")
  dec <- dec[order(dec$query_code, dec$ref_code, method = "radix"),
             c(first, setdiff(names(dec), first))]
  rownames(dec) <- NULL
  if (!is.null(log_file)) fm_write_csv(log, log_file)
  message("fm_review_consolidate(): ", length(unique(dec$query_code)),
          " queries decided (", nrow(dec),
          " rows; ", sum(dec$n_ref_items > 1),
          " rows of queries with several reference items); ",
          sum(st$answered), " of ", nrow(st), " groups answered")
  structure(list(decisions = dec, log = log, status = st, report = report),
            class = "fm_review_consolidate")
}

# ---- internal ----------------------------------------------------------------
.fm_assign_groups <- function(query_code, groups) {
  if (is.null(groups)) return(data.frame(group = query_code,
                                         level = NA_character_,
                                         stringsAsFactors = FALSE))
  if (!all(c("code", "group", "level") %in% names(groups)))
    stop("`groups` needs columns code, group and level.", call. = FALSE)
  i <- match(query_code, as.character(groups$code))
  data.frame(group = ifelse(is.na(i), query_code,
                            as.character(groups$group[i])),
             level = as.character(groups$level[i]), stringsAsFactors = FALSE)
}

# qs: one row per query with group, level, answered
.fm_group_status <- function(qs, whole_level) {
  st <- do.call(rbind, lapply(split(qs, factor(qs$group,
                                               levels = unique(qs$group))),
                              function(g) {
    w <- !is.na(g$level) & g$level == whole_level
    p <- g[!w, ]
    whole_ok <- any(w) && any(g$answered[w])
    parts_ok <- nrow(p) > 0 && all(p$answered)
    data.frame(group = g$group[1], n_queries = nrow(g), has_whole = any(w),
               whole_answered = whole_ok,
               n_parts = nrow(p), n_parts_answered = sum(p$answered),
               answered = if (any(w)) whole_ok || parts_ok else all(g$answered),
               whole_and_parts = whole_ok && any(p$answered),
               stringsAsFactors = FALSE)
  }))
  rownames(st) <- NULL
  # later assignments take precedence over earlier ones
  st$status <- ifelse(st$whole_answered | st$n_parts_answered > 0,
                      "partly answered", "no decision")
  st$status[st$answered] <- "answered"
  st$status[st$answered & st$whole_and_parts] <-
    "answered (whole item and parts)"
  st
}

# name of the reference-list sheet recorded in the settings sheet (NULL if none)
.fm_ref_list_sheet <- function(file) {
  sh <- openxlsx::getSheetNames(file)
  if (!"settings" %in% sh) return(NULL)
  st <- openxlsx::read.xlsx(file, sheet = "settings", colNames = TRUE)
  v <- st$value[st$setting == "reference_list_sheet"]
  if (length(v) != 1 || is.na(v) || v == "" || !v %in% sh) return(NULL)
  v
}


# columns exported by fm_review_export(): from the settings sheet, or (older
# workbooks) the columns with known names
.fm_exported_cols <- function(file, cols) {
  sh <- openxlsx::getSheetNames(file)
  if ("settings" %in% sh) {
    st <- openxlsx::read.xlsx(file, sheet = "settings")
    v <- st$value[st$setting == "review_columns"]
    if (length(v) == 1 && !is.na(v) && v != "")
      return(strsplit(v, ",", fixed = TRUE)[[1]])
  }
  known <- .fm_review_schema$column
  cols[cols %in% known | grepl("^(query|ref)_|^state_|^(q|r)_|_candidate$",
                               cols)]
}
