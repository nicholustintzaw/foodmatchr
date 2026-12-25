#' Match-result codes used in manual review
#'
#' Returns the code list reviewers use in the `match_code` column of the
#' review workbook. It follows the documentation categories of the
#' Diet-vs-EI matching workflow (exact / with assumption / proxy /
#' unmatched), with form gaps and multi-ingredient matches split out.
#' **The code list is a draft for team confirmation.** It is stored in
#' `inst/extdata/lexicon/match_codes.csv`.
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
  utils::read.csv(file, stringsAsFactors = FALSE, encoding = "UTF-8")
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
                             drop = NULL,
                             candidate_flag = "has_candidate", col_order = NULL,
                             list_labels = c(query = "query list",
                                             ref = "reference list"),
                             column_notes = NULL) {
  .fm_check_export_args(x, file, overwrite, list_labels, ref_list_sheet)
  rev <- .fm_review_rows(x, candidate_flag)
  rev <- .fm_drop_decided(rev, decision_log, include_decided)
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
  openxlsx::writeData(wb, "instructions", data.frame(
    instructions = .fm_instruction_lines(ql, rl, candidate_flag,
                                         if (has_rl) ref_list_sheet)))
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
          length(unique(.fm_item_of_row(rev))), " items, ", nrow(rev),
          " rows)")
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
#' Run [fm_review_qc()] first: it lists the same problems, and more, row by row.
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
  if (!"query_code" %in% names(rev))
    rev$query_code <- sub("[|][^|]*$", "", as.character(rev$review_id))
  for (cc in setdiff(.fm_reviewer_cols, names(rev))) rev[[cc]] <- NA
  for (cc in .fm_text_cols) rev[[cc]] <- as.character(rev[[cc]])
  rev$select_final <- suppressWarnings(as.integer(rev$select_final))
  rev$match_code <- suppressWarnings(as.integer(rev$match_code))
  codes <- fm_match_codes()

  sel <- rev[!is.na(rev$select_final) & rev$select_final == 1, ]
  items <- unique(rev$query_code)
  report <- data.frame(query_code = items, status = "open",
                       reason = "no selection", stringsAsFactors = FALSE)
  blank <- function(v) is.na(v) | trimws(v) == ""
  ok_rows <- list()
  for (q in unique(sel$query_code)) {
    s <- sel[sel$query_code == q, ]
    err <- character(0)
    if (anyNA(s$match_code) || !all(s$match_code %in% codes$code))
      err <- c(err, "missing or invalid match_code")
    # match codes can be empty (NA): %in% treats NA as "no", where == would
    # give NA
    if (!allow_multi && nrow(s) > 1 &&
        !all(s$match_code %in% 5)) # nolint: scalar_in_linter.
      err <- c(err, "several rows selected without match_code 5")
    man_bad <- s$row_type == "manual_entry" & blank(s$manual_ref_code) &
      !(s$match_code %in% 9) # nolint: scalar_in_linter.
    if (any(man_bad))
      err <- c(err, "manual row selected without manual_ref_code")
    needs_note <- s$match_code %in% c(3, 4) & blank(s$comment) &
      blank(s$assumption_note)
    if (any(needs_note))
      err <- c(err, "code 3/4 without comment or assumption_note")
    needs_final <- s$match_code %in% c(3, 4) & blank(s$final_note)
    if (any(needs_final)) err <- c(err, "code 3/4 without final_note")
    if (length(err)) {
      report$status[report$query_code == q] <- "error"
      report$reason[report$query_code == q] <- paste(err, collapse = "; ")
    } else {
      report$status[report$query_code == q] <- "imported"
      report$reason[report$query_code == q] <- ""
      ok_rows[[q]] <- s
    }
  }

  new <- if (length(ok_rows)) do.call(rbind, ok_rows) else sel[0, ]
  if (nrow(new)) {
    is_man <- new$row_type == "manual_entry"
    new$ref_code[is_man] <- new$manual_ref_code[is_man]
    new$ref_name[is_man] <-
      if ("manual_ref_name" %in% names(new)) new$manual_ref_name[is_man] else NA
    um <- new$match_code %in% 9 # nolint: scalar_in_linter. NA-safe
    new$ref_code[um] <- NA; new$ref_name[um] <- NA
  }
  log_new <- data.frame(
    query_code = new$query_code, query_name = new$query_name,
    ref_code = new$ref_code, ref_name = new$ref_name,
    match_code = new$match_code,
    match_label = codes$label[match(new$match_code, codes$code)],
    source_row = new$row_type,
    form_gap = if ("form_gap" %in% names(new)) new$form_gap else NA,
    form_gap_note = new$form_gap_note, assumption_note = new$assumption_note,
    comment = new$comment, expert_question = new$expert_question,
    expert_response = new$expert_response, reviewer = new$reviewer,
    review_date = new$review_date, final_note = new$final_note,
    final_reviewer = new$final_reviewer, final_date = new$final_date,
    round = as.character(new$round),
    reference_version = reference_version,
    imported_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    source_file = basename(file), stringsAsFactors = FALSE)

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
