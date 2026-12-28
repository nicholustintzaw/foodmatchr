#' Match-result codes used in manual review
#'
#' Returns the code list reviewers use in the `match_code` column of the
#' review workbook. It follows the documentation categories of the
#' Diet-vs-EI matching workflow (exact / with assumption / proxy /
#' unmatched), with form gaps and multi-ingredient matches split out.
#' **The code list is a draft for team confirmation.** It is stored in
#' `inst/extdata/lexicon/match_codes.csv`, with the provenance columns
#' `source` and `scope` like the other lexicon tables (see [fm_lexicon()]);
#' these two columns are not returned.
#'
#' @param file Optional path to a custom code table with columns `code`,
#'   `label`, `definition`.
#' @return A data frame of codes.
#' @export
#' @examples
#' fm_match_codes()
fm_match_codes <- function(file = NULL) {
  if (is.null(file))
    file <- system.file("extdata", "lexicon", "match_codes.csv",
                        package = "foodmatchr")
  codes <- utils::read.csv(file, stringsAsFactors = FALSE, encoding = "UTF-8")
  codes[, setdiff(names(codes), c("source", "scope")), drop = FALSE]
}

#' Export candidates for manual review
#'
#' Writes an Excel workbook for reviewers. The **query list** holds the
#' items that need a match (e.g. diet food items); the **reference list**
#' holds the items they are matched to (e.g. outlet or database foods).
#' The sheets, in this order:
#'
#' * **metadata**: what the workbook is for, what the query and reference
#'   lists are (`list_labels`), what each sheet holds, and the meaning of
#'   every column of the review and reference-list sheets (for reviewers
#'   who have not used the package).
#' * **instructions**: how to fill in the review sheet.
#' * **review**: one row per query item x candidate, sorted by rank, followed
#'   by one `manual_entry` row per item for a reference item found by hand
#'   (or for an "unmatched" decision). Items that failed the identity stage
#'   get only the manual row. Column `has_candidate` (name set by
#'   `candidate_flag`) is "yes" on every row of an item with at least one
#'   candidate and "no" on the manual row of an item without one.
#'   * Key columns (`review_id`, `query_code`, `ref_code`, ...) are stored as
#'     text and should not be edited.
#'   * Reviewers fill in, in this order: `select_final` (1 = chosen),
#'     `match_code` (see the codes sheet), `manual_ref_code` /
#'     `manual_ref_name` (manual rows only), `form_gap_note`,
#'     `assumption_note`, `comment`, `reviewer`, `review_date`, then
#'     `expert_question` / `expert_response`, then the final consolidated
#'     note on the review and the expert answer: `final_note`,
#'     `final_reviewer`, `final_date`. Codes 3 and 4 need a reason
#'     (`comment` or `assumption_note`) and a `final_note`.
#'   * Columns a user adds by hand are ignored by [fm_review_import()] and
#'     [fm_review_consolidate()] and listed by [fm_review_qc()].
#'   * With `group_repeats = TRUE`, query items whose names are the same after
#'     cleaning ([fm_clean()]: case, punctuation, spacing) form a name group.
#'     Column `name_group` (after the candidate flag) holds the code of the
#'     group's lead item (the lowest code); the other items of the group come
#'     right after it, with all their rows. The reviewer decides the lead and
#'     puts 1 in `apply_to_repeats` (after `match_code`) on its selected
#'     row(s); [fm_review_import()] then gives the same decision to the items
#'     of the group that have no selection of their own. An item decided on
#'     its own rows keeps its own decision. Without `group_repeats`, the
#'     review sheet has neither column.
#'   * With `prior_decisions` (an earlier final decision list), earlier
#'     decisions for the same query name (after [fm_clean()]) are shown as
#'     suggestions in column `prior_decision` (after the candidate flag):
#'     "code <match code> <label> (<prior_source>)", plus the earlier final
#'     note. The candidate row of the earlier reference item is labelled; an
#'     earlier "unmatched" labels the manual row; an earlier reference item
#'     that is not a candidate is added as an extra row with `row_type`
#'     `prior_suggestion` (rank 98). Nothing is selected for the reviewer, and
#'     the reviewer's `match_code` is the final decision. Use it only when the
#'     earlier and the current reference lists share their codes (for
#'     example the same food composition or emission database); a
#'     country-specific reference list cannot take decisions made with
#'     another country's list. With `ref_list`, earlier codes not in its
#'     first column are left out, with a message.
#' * **match_codes**: the code list.
#' * **reference_list** (name set by `ref_list_sheet`), if `ref_list` is
#'   given: the reference list to search for a manual match;
#'   `manual_ref_code` gets a drop-down of its first column.
#' * **settings**: matching settings, review round, run date, the names of
#'   the reference-list sheet and candidate flag (read back by
#'   [fm_review_qc()]).
#'
#' @param x An `fm_candidates` object from [fm_match()].
#' @param file Path of the `.xlsx` workbook to write.
#' @param query_info Optional data frame with extra query columns to show
#'   (for example local name, consumption count), keyed by a `code` column.
#' @param ref_info Optional data frame with extra reference columns (for
#'   example the reference food group), keyed by a `code` column.
#' @param decision_log Optional decision log (data frame or CSV path) from
#'   [fm_review_import()]. Items that already have a closed decision are
#'   left out, unless `include_decided = TRUE`.
#' @param round Review round number, written to every row.
#' @param include_decided Re-export items that already have a decision.
#' @param overwrite Overwrite an existing file.
#' @param ref_list Optional data frame written as an extra sheet: the
#'   reference items a reviewer can enter in `manual_ref_code`. Its first
#'   column must be the reference code.
#' @param ref_list_sheet Name of that sheet (default `"reference_list"`).
#' @param list_labels Named character vector, `query` and `ref`: what
#'   the two lists are, in plain words, shown in the metadata and
#'   instructions sheets (e.g. `c(query = "diet food items, Vietnam",
#'   ref = "food environment (outlet audit) foods, Vietnam")`).
#' @param column_notes Optional named character vector: the meaning of
#'   columns added through `query_info`, `ref_info` or `ref_list` (names =
#'   column names as they appear in the workbook), shown in the metadata
#'   sheet. Other columns get a generic description.
#' @param drop Optional regular expressions (matched to whole column names)
#'   of evidence or info columns to leave out of the review sheet, for
#'   example `c("state_.*", "channel")`. `query_code` and `rank` may be
#'   dropped (both are part of `review_id`; [fm_review_import()] reads
#'   `query_code` from it). `review_id`, `round`, `row_type`, `query_name`,
#'   `ref_code`, `ref_name`, the candidate flag, `select_final`, `match_code`
#'   and `manual_ref_code` are always kept.
#' @param col_order Optional column names: these columns come first, in
#'   this order; the other columns follow in the default order. Names not
#'   in the sheet are ignored.
#' @param group_repeats Mark query items with the same name (see above), so
#'   one decision can be given to all of them. Default `FALSE`: the review
#'   sheet is unchanged.
#' @param prior_decisions Optional earlier final decision list (data frame or
#'   CSV path), for example the `decisions` table of [fm_review_consolidate()]
#'   from earlier work with the same reference list. Needs `query_name`,
#'   `ref_code` and `match_code`; `ref_name` and `final_note` are used when
#'   present. Default `NULL`: the review sheet is unchanged.
#' @param prior_source Short label of where the earlier decisions come from,
#'   shown in `prior_decision` (e.g. `"GDQS review 2025"`).
#' @param candidate_flag Name of the yes / no column that says whether the
#'   item has any candidate.
#' @return Invisibly, the review table that was written.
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
#'   fm_review_export(m, f, overwrite = TRUE,
#'                    list_labels = c(query = "diet food list",
#'                                    ref = "reference food list"))
#'   print(openxlsx::getSheetNames(f))
#'   head(openxlsx::read.xlsx(f, sheet = "review")[, c("review_id",
#'                                                     "row_type", "query_name",
#'                                                     "ref_code", "ref_name")])
#' }
#' @export
fm_review_export <- function(x, file, query_info = NULL, ref_info = NULL,
                             decision_log = NULL, round = 1,
                             include_decided = FALSE, overwrite = FALSE,
                             ref_list = NULL, ref_list_sheet = "reference_list",
                             drop = NULL, prior_decisions = NULL,
                             candidate_flag = "has_candidate", col_order = NULL,
                             list_labels = c(query = "query list",
                                             ref = "reference list"),
                             column_notes = NULL, group_repeats = FALSE,
                             prior_source = "earlier decisions") {
  .fm_check_export_args(x, file, overwrite, list_labels, ref_list_sheet)
  rev <- .fm_review_rows(x, candidate_flag)
  rev <- .fm_drop_decided(rev, decision_log, include_decided)
  rev <- .fm_reuse_options(rev, group_repeats, prior_decisions, prior_source,
                           ref_list, candidate_flag)
  if (!is.null(query_info))
    rev <- .fm_add_info(rev, query_info, "query_code", "query_")
  if (!is.null(ref_info)) rev <- .fm_add_info(rev, ref_info, "ref_code", "ref_")
  rev <- .fm_arrange_review(rev, round, candidate_flag, drop, col_order)

  # ---- workbook: sheets in reading order ----
  ql <- unname(list_labels[["query"]]); rl <- unname(list_labels[["ref"]])
  has_rl <- !is.null(ref_list)
  if (has_rl) stopifnot(is.data.frame(ref_list), nrow(ref_list) > 0)
  wb <- openxlsx::createWorkbook()
  for (sh in .fm_export_sheets(nrow(rev) > 0, has_rl, ref_list_sheet))
    openxlsx::addWorksheet(wb, sh)
  key_cols <- .fm_key_cols(candidate_flag)
  .fm_write_review_sheet(wb, rev, key_cols)
  if (nrow(rev)) .fm_write_codes_sheet(wb, rev)
  if (has_rl) .fm_write_ref_list_sheet(wb, rev, ref_list, ref_list_sheet)
  .fm_review_sheet_layout(wb, rev)
  ins <- .fm_instruction_lines(ql, rl, candidate_flag,
                               if (has_rl) ref_list_sheet, names(rev))
  openxlsx::writeData(wb, "instructions", data.frame(instructions = ins))
  openxlsx::setColWidths(wb, "instructions", cols = 1, widths = 140)
  openxlsx::writeData(wb, "settings", .fm_settings_table(
    x$settings, rev, round, ql, rl, if (has_rl) ref_list_sheet else "",
    candidate_flag))
  .fm_write_metadata(wb, rev = rev, ref_list = ref_list,
                     ref_list_sheet = ref_list_sheet, ql = ql, rl = rl,
                     candidate_flag = candidate_flag, key_cols = key_cols,
                     column_notes = column_notes,
                     round = round, has_codes = nrow(rev) > 0)
  openxlsx::activeSheet(wb) <- 1
  openxlsx::saveWorkbook(wb, file, overwrite = overwrite)
  message("Review workbook written: ", file, " (",
          length(unique(.fm_item_of_row(rev))), " items, ", nrow(rev), " rows)")
  invisible(rev)
}

#' Import a completed review workbook and update the decision log
#'
#' Reads the `review` sheet of a workbook written by [fm_review_export()],
#' validates the reviewer input and appends valid decisions to the decision
#' log.
#'
#' Checks:
#' * with `allow_multi = FALSE`, each item has at most one row with
#'   `select_final = 1`, unless all its selected rows have `match_code` 5
#'   (multiple match). The default, `allow_multi = TRUE`, accepts several
#'   selected rows, because the review may still be in progress;
#' * selected rows have a valid `match_code`;
#' * a selected manual row has `manual_ref_code`, unless `match_code` is 9
#'   (unmatched);
#' * codes 3 and 4 have a reason (comment or assumption note) and a
#'   `final_note`.
#'
#' Unmatched decisions (`match_code` 9) get an empty `ref_code` and `ref_name`,
#' also when a candidate row was selected.
#'
#' Name groups (workbooks exported with `group_repeats = TRUE`): when the
#' lead item of a group has a valid decision with `apply_to_repeats = 1`, the
#' items of its group without a selection of their own get the same decision.
#' Their log rows have `source_row = "copied"` and `copied_from` = the lead's
#' code (the column `copied_from` is in the log only for such workbooks). An
#' item with its own selection keeps its own decision; the report says so.
#'
#' Earlier decisions (workbooks exported with `prior_decisions`): the
#' reviewer's `match_code` is the final decision. `source_row` says whether
#' the chosen row was the earlier decision: `"candidate = prior"` (the
#' labelled candidate row, not with code 9), `"manual_entry = prior"` (the
#' earlier decision was unmatched and the reviewer also chose code 9) or
#' `"prior_suggestion"` (the row added for an earlier reference item that
#' was not a candidate). The log (and the decisions of
#' [fm_review_consolidate()]) has a column `prior_decision` after
#' `source_row`: all earlier decisions of the item, joined by "; ", empty for
#' items without one, so a different item or code stays visible after
#' consolidation (the column is in the log only for such workbooks).
#'
#' Run [fm_review_qc()] first: it lists the same problems, and more, row by row.
#'
#' The log column `lexicon` is the record of the lexicon the candidates were
#' made with ("name | scope | fingerprint", see [fm_lexicon()]), read from
#' the workbook's `settings` sheet; it is empty for workbooks exported by an
#' older version.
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
#' Items with errors are not imported; they are listed in the report.
#' Items without a selection stay **open** and return in the next export.
#' The log is append-only, so earlier rounds are kept as an audit trail;
#' [fm_current_decisions()] gives the latest decision per item.
#'
#' @param file Path of the reviewed workbook.
#' @param decision_log Existing decision log (data frame or CSV path), or
#'   `NULL` to start a new one.
#' @param reference_version Label of the reference database version (for
#'   example the Intake / EI file name or date).
#' @param log_file Optional CSV path; if given, the updated log is written
#'   there.
#' @param allow_multi If `TRUE` (default, review stage), an item may have
#'   several selected rows with any match code; all are imported. If `FALSE`,
#'   several selected rows are an error unless all have `match_code` 5. This
#'   is the rule [fm_review_consolidate()] applies by default.
#' @return A list of class `fm_review_import` with `log` (the updated
#'   decision log), `report` (one row per item: imported / open / error and
#'   the reason) and `summary`. Printing it shows the counts and the items
#'   with errors.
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
#'   # a reviewer fills in the workbook in Excel; here two decisions are set in
#'   # code:
#'   # the rank-1 candidate of the first two query items, code 1 (exact or
#'   # close match)
#'   x <- openxlsx::read.xlsx(f, sheet = "review")
#'   pick <- which(x$review_id %in% c("D001|r1", "D002|r1"))
#'   x$select_final[pick] <- 1
#'   x$match_code[pick] <- 1
#'   wb <- openxlsx::loadWorkbook(f)
#'   openxlsx::writeData(wb, "review", x)
#'   openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
#'
#'   log_file <- file.path(tempdir(), "decision_log.csv")
#'   unlink(log_file)
#'   res <- fm_review_import(f, log_file = log_file)
#'   print(res$summary)
#'   head(res$report)
#' }
#' @export
fm_review_import <- function(file, decision_log = NULL,
                             reference_version = NA_character_,
                             log_file = NULL, allow_multi = TRUE) {
  if (!requireNamespace("openxlsx", quietly = TRUE))
    stop("Package 'openxlsx' is needed.", call. = FALSE)
  rev <- openxlsx::read.xlsx(file, sheet = "review", detectDates = FALSE)
  .fm_check_review_sheet(rev, file, "fm_review_import()")
  rev <- .fm_import_prepare(rev)
  sel <- .fm_import_copy(rev, .fm_import_selected(rev, allow_multi))
  report <- sel$report
  log_new <- .fm_log_add_prior(
    .fm_import_log_rows(.fm_import_final_ref(sel$new), reference_version,
                        file), rev)

  old <- .fm_read_log(decision_log)
  log <- if (is.null(old)) log_new else .fm_bind_fill(old, log_new)
  if (!is.null(log_file))
    utils::write.csv(log, log_file, row.names = FALSE, fileEncoding = "UTF-8",
                     na = "")

  summ <- table(factor(report$status, levels = c("imported", "open", "error")))
  message("fm_review_import(): ", summ[["imported"]], " imported, ",
          summ[["open"]], " open, ", summ[["error"]], " with errors")
  structure(list(log = log, report = report, summary = summ),
            class = "fm_review_import")
}

#' Current decision per item from a decision log
#'
#' Keeps the rows from each item's latest import (by `imported_at`, then
#' `round`). Several rows per item remain only for multi-ingredient
#' decisions.
#'
#' @param decision_log Decision log (data frame or CSV path).
#' @return The current decisions, with a `status` column (`"decided"`).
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
#'   # two decisions, set in code here (a reviewer does this in Excel)
#'   x <- openxlsx::read.xlsx(f, sheet = "review")
#'   pick <- which(x$review_id %in% c("D001|r1", "D002|r1"))
#'   x$select_final[pick] <- 1
#'   x$match_code[pick] <- 1
#'   wb <- openxlsx::loadWorkbook(f)
#'   openxlsx::writeData(wb, "review", x)
#'   openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
#'
#'   res <- fm_review_import(f)
#'   # the latest decision per query item: what a next round leaves out
#'   fm_current_decisions(res$log)[, c("query_code", "query_name", "ref_code",
#'                                     "match_code", "status")]
#' }
#' @export
fm_current_decisions <- function(decision_log) {
  log <- .fm_read_log(decision_log)
  if (is.null(log) || !nrow(log))
    return(data.frame(query_code = character(0), status = character(0)))
  key <- paste(log$imported_at,
               sprintf("%05d", suppressWarnings(as.integer(log$round))))
  latest <- stats::ave(key, log$query_code, FUN = max)
  cur <- log[key == latest, ]
  cur$status <- "decided"
  rownames(cur) <- NULL
  cur
}

# ---- internal ----------------------------------------------------------------
.fm_read_log <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.character(x)) {
    if (!file.exists(x)) return(NULL)
    x <- utils::read.csv(x, colClasses = "character", encoding = "UTF-8")
  }
  x$match_code <- suppressWarnings(as.integer(x$match_code))
  x
}

.fm_bind_fill <- function(a, b) {
  for (cc in setdiff(names(b), names(a))) a[[cc]] <- rep(NA, nrow(a))
  for (cc in setdiff(names(a), names(b))) b[[cc]] <- rep(NA, nrow(b))
  rbind(a, b[, names(a)])
}
