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

# columns the reviewer fills in
# (first review, then expert, then the final consolidated note)
.fm_reviewer_cols <- c("select_final", "match_code", "manual_ref_code",
                       "manual_ref_name", "form_gap_note", "assumption_note",
                       "comment", "reviewer", "review_date", "expert_question",
                       "expert_response", "final_note", "final_reviewer",
                       "final_date")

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
  if (!is.character(list_labels) ||
      !all(c("query", "ref") %in% names(list_labels)))
    stop("`list_labels` must be a named character vector with `query` and ",
         "`ref`.", call. = FALSE)
  if (!grepl("^[^][*?:/\\\\]{1,31}$", ref_list_sheet) ||
      tolower(ref_list_sheet) %in% c("metadata", "instructions", "review",
                                     "match_codes", "settings"))
    stop("`ref_list_sheet` must be a valid sheet name other than the ",
         "standard sheets.", call. = FALSE)
  if (!requireNamespace("openxlsx", quietly = TRUE))
    stop("Package 'openxlsx' is needed.", call. = FALSE)
  stopifnot(inherits(x, "fm_candidates"))
  if (file.exists(file) && !overwrite)
    stop("File exists: ", file, " (use overwrite = TRUE).", call. = FALSE)

  cand <- x$candidates
  evid <- c("rank", "channel", "identity_score", "form_score", "other_score",
            "total", "form_gap",
            grep("^state_", names(cand), value = TRUE),
            "q_identity", "r_identity",
            grep(paste0("^(q|r)_(cooking|preservation|physical|processing|",
                        "part|maturity|fat|additive|implied|descriptor)$"),
                 names(cand), value = TRUE))
  cand_rows <- data.frame(row_type = rep("candidate", nrow(cand)),
                          cand[, c("query_code", "query_name", "ref_code",
                                   "ref_name", evid)],
                          stringsAsFactors = FALSE)

  # one manual-entry row per query item (incl. those with no identity match)
  q_all <- unique(rbind(
    data.frame(query_code = cand$query_code, query_name = cand$query_name,
               no_identity_candidate = 0L),
    if (nrow(x$no_identity_match))
      data.frame(query_code = x$no_identity_match$code,
                 query_name = x$no_identity_match$name,
                 no_identity_candidate = 1L)))
  q_all <- q_all[!duplicated(q_all$query_code), ]
  manual <- data.frame(row_type = "manual_entry", query_code = q_all$query_code,
                       query_name = q_all$query_name, ref_code = NA_character_,
                       ref_name = NA_character_, rank = 99L,
                       stringsAsFactors = FALSE)
  rev <- .fm_bind_fill(cand_rows, manual)
  rev[[candidate_flag]] <- ifelse(
    q_all$no_identity_candidate[match(rev$query_code, q_all$query_code)] == 1L,
    "no", "yes")

  # drop items already decided
  if (!is.null(decision_log) && !include_decided) {
    cur <- fm_current_decisions(decision_log)
    done <- cur$query_code[cur$status == "decided"]
    rev <- rev[!rev$query_code %in% done, ]
  }

  add_info <- function(rev, info, key, prefix) {
    stopifnot("code" %in% names(info))
    extra <- info[, setdiff(names(info), c("name", "name_en")), drop = FALSE]
    names(extra)[names(extra) != "code"] <-
      paste0(prefix, names(extra)[names(extra) != "code"])
    cbind(rev, extra[match(rev[[key]], as.character(extra$code)),
                     setdiff(names(extra), "code"), drop = FALSE])
  }
  if (!is.null(query_info))
    rev <- add_info(rev, query_info, "query_code", "query_")
  if (!is.null(ref_info))   rev <- add_info(rev, ref_info, "ref_code", "ref_")

  rev <- rev[order(rev$query_code, rev$rank), ]
  rev$round <- as.character(round)
  rev$review_id <- paste(rev$query_code,
                         ifelse(rev$row_type == "manual_entry", "manual",
                                paste0("r", rev$rank)),
                         sep = "|")
  for (cc in .fm_reviewer_cols) rev[[cc]] <- NA_character_
  key_cols <- c("review_id", "round", "row_type", "query_code", "query_name",
                "ref_code", "ref_name", candidate_flag)
  front <- c(key_cols,
             setdiff(grep("^(query|ref)_", names(rev), value = TRUE), key_cols),
             "rank", "total", "identity_score", "form_score", "other_score",
             "form_gap", .fm_reviewer_cols)
  rev <- rev[, c(front, setdiff(names(rev), front))]
  for (cc in c("review_id", "query_code", "ref_code", "manual_ref_code"))
    rev[[cc]] <- as.character(rev[[cc]])
  if (length(drop)) {
    keep_always <- c(setdiff(key_cols, "query_code"), "select_final",
                     "match_code", "manual_ref_code")
    hit <- Reduce(
      `|`,
      lapply(drop, function(p) grepl(paste0("^(", p, ")$"), names(rev))),
      FALSE)
    if (any(hit & names(rev) %in% keep_always))
      warning("drop: always-kept columns not dropped: ",
              toString(names(rev)[hit & names(rev) %in% keep_always]),
              call. = FALSE)
    rev <- rev[, !hit | names(rev) %in% keep_always, drop = FALSE]
  }
  if (length(col_order))
    rev <- rev[, c(intersect(col_order, names(rev)),
                   setdiff(names(rev), col_order)), drop = FALSE]
  # query_code, also when that column is dropped
  item_of_row <- sub("[|][^|]*$", "", rev$review_id)
  rownames(rev) <- NULL

  # ---- workbook: sheets in reading order ----
  ql <- unname(list_labels[["query"]]); rl <- unname(list_labels[["ref"]])
  has_rl <- !is.null(ref_list)
  if (has_rl) stopifnot(is.data.frame(ref_list), nrow(ref_list) > 0)
  wb <- openxlsx::createWorkbook()
  for (sh in c("metadata", "instructions", "review",
               if (nrow(rev)) "match_codes", if (has_rl) ref_list_sheet,
               "settings"))
    openxlsx::addWorksheet(wb, sh)

  # review
  openxlsx::writeData(wb, "review", rev, withFilter = TRUE)
  hdr_key <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#D9D9D9",
                                   wrapText = TRUE)
  hdr_rev <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#FCE4B6",
                                   wrapText = TRUE)
  hdr_evd <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#DDEBF7",
                                   wrapText = TRUE)
  col_of <- function(nm) { i <- match(nm, names(rev)); i[!is.na(i)] }
  openxlsx::addStyle(wb, "review", hdr_evd, rows = 1, cols = seq_along(rev))
  openxlsx::addStyle(wb, "review", hdr_key, rows = 1, cols = col_of(key_cols))
  openxlsx::addStyle(wb, "review", hdr_rev, rows = 1,
                     cols = col_of(.fm_reviewer_cols))
  # shade alternate query items; highlight manual rows
  grp <- cumsum(!duplicated(item_of_row)) %% 2 == 0
  if (any(grp))
    openxlsx::addStyle(wb, "review", openxlsx::createStyle(fgFill = "#F7F7F7"),
                       rows = which(grp) + 1, cols = seq_along(rev),
                       gridExpand = TRUE)
  man <- which(rev$row_type == "manual_entry") + 1
  if (length(man))
    openxlsx::addStyle(wb, "review",
                       openxlsx::createStyle(fontColour = "#7F6000",
                                             textDecoration = "italic"),
                       rows = man, cols = seq_along(rev), gridExpand = TRUE,
                       stack = TRUE)
  n <- nrow(rev) + 1
  if (nrow(rev)) {
    openxlsx::dataValidation(wb, "review", cols = col_of("select_final"),
                             rows = 2:n, type = "list", value = '"0,1"')
    codes <- fm_match_codes()
    openxlsx::writeData(wb, "match_codes", codes)
    openxlsx::addStyle(wb, "match_codes", hdr_evd, rows = 1,
                       cols = seq_along(codes))
    openxlsx::setColWidths(wb, "match_codes", cols = 1:3, widths = c(8, 28, 80))
    openxlsx::dataValidation(wb, "review", cols = col_of("match_code"),
                             rows = 2:n, type = "list",
                             value = paste0("'match_codes'!$A$2:$A$",
                                            nrow(codes) + 1))
  }
  if (has_rl) {
    openxlsx::writeData(wb, ref_list_sheet, ref_list, withFilter = TRUE)
    openxlsx::addStyle(wb, ref_list_sheet, hdr_evd, rows = 1,
                       cols = seq_along(ref_list))
    openxlsx::freezePane(wb, ref_list_sheet, firstRow = TRUE)
    openxlsx::setColWidths(wb, ref_list_sheet, cols = seq_along(ref_list),
                           widths = "auto")
    if (nrow(rev))
      openxlsx::dataValidation(wb, "review", cols = col_of("manual_ref_code"),
                               rows = 2:n, type = "list",
                               value = paste0("'", ref_list_sheet,
                                              "'!$A$2:$A$",
                                              nrow(ref_list) + 1))
  }
  openxlsx::freezePane(wb, "review", firstActiveRow = 2,
                       firstActiveCol = col_of("ref_name") + 1)
  openxlsx::setColWidths(wb, "review",
                         cols = col_of(c("query_name", "ref_name")),
                         widths = 40)
  openxlsx::setColWidths(wb, "review",
                         cols = col_of(c("comment", "form_gap")), widths = 30)

  # instructions
  rs <- if (has_rl) paste0(" (pick it from the ", ref_list_sheet,
                           " sheet)") else ""
  openxlsx::writeData(wb, "instructions", data.frame(instructions = c(
    paste0("Query list = ", ql,
           ": the items that need a match. Reference list = ", rl,
           ": the items they can be matched to."),
    "Start with the metadata sheet: it explains every sheet and every column.",
    paste0("Review sheet: one block per query item: its candidate rows ",
           "(rank 1 = best) and one manual_entry row."),
    paste0(candidate_flag, " = no: the query item has no proposed candidate; ",
           "only its manual_entry row is shown (filter on it)."),
    paste0("Grey header = keys: do not edit. ",
           "Orange header = reviewer columns. ",
           "Blue header = evidence and information."),
    paste0("Choose the final match: select_final = 1 on that row and give a ",
           "match_code (see the match_codes sheet)."),
    paste0("Several selected rows for one query item are listed in the QC ",
           "for a team decision (keep one, or keep several on purpose)."),
    paste0("Correct item not among the candidates (or no candidate): ",
           "on the manual_entry row, fill manual_ref_code = the reference code",
           rs, ", manual_ref_name, select_final = 1 and a match_code ",
           "(e.g. 4 = proxy)."),
    paste0("No defensible match: manual_entry row, select_final = 1, ",
           "match_code = 9 (a reason in comment is optional but useful)."),
    paste0("Codes 3 (assumption) and 4 (proxy) need a reason ",
           "(comment or assumption_note) and a final_note."),
    paste0("Column order of the reviewer part: first review ",
           "(select_final ... review_date), then expert_question / ",
           "expert_response, then the final consolidated note: final_note, ",
           "final_reviewer, final_date."),
    paste0("Columns you add yourself are kept in your file but not used when ",
           "the decisions are consolidated."),
    paste0("Leave select_final empty for items still open (e.g. waiting for ",
           "an expert response); they return in the next round."),
    "Rows with select_final = 0 or empty are not imported as decisions.")))
  openxlsx::setColWidths(wb, "instructions", cols = 1, widths = 140)

  # settings
  st <- x$settings
  openxlsx::writeData(wb, "settings", data.frame(
    setting = c(names(st), "review_round", "exported_at", "query_list",
                "reference_list", "reference_list_sheet", "candidate_flag",
                "foodmatchr_version", "review_columns"),
    value = c(vapply(st, function(v) if (is.null(v)) "NULL" else
                       paste(names(v), v,
                             sep = ifelse(is.null(names(v)), "", "="),
                             collapse = ", "), ""),
              as.character(round), format(Sys.time(), "%Y-%m-%d %H:%M"), ql, rl,
              if (has_rl) ref_list_sheet else "", candidate_flag,
              as.character(utils::packageVersion("foodmatchr")),
              paste(names(rev), collapse = ","))))

  # metadata
  .fm_write_metadata(wb, rev = rev, ref_list = ref_list,
                     ref_list_sheet = ref_list_sheet, ql = ql, rl = rl,
                     candidate_flag = candidate_flag, key_cols = key_cols,
                     column_notes = column_notes,
                     round = round, has_codes = nrow(rev) > 0)
  openxlsx::activeSheet(wb) <- 1
  openxlsx::saveWorkbook(wb, file, overwrite = overwrite)
  message("Review workbook written: ", file, " (", length(unique(item_of_row)),
          " items, ", nrow(rev), " rows)")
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
  need <- c("review_id", "round", "row_type", "query_name", "ref_code",
            "ref_name", "select_final", "match_code", "manual_ref_code")
  if (!"query_code" %in% names(rev))
    rev$query_code <- sub("[|][^|]*$", "", as.character(rev$review_id))
  miss <- setdiff(need, names(rev))
  if (length(miss))
    stop("Not a foodmatchr review sheet; missing: ", toString(miss),
         call. = FALSE)
  for (cc in setdiff(c(need, .fm_reviewer_cols), names(rev))) rev[[cc]] <- NA
  chr <- c("review_id", "query_code", "ref_code", "manual_ref_code",
           "manual_ref_name", "comment", "assumption_note", "form_gap_note",
           "expert_question", "expert_response", "reviewer", "review_date",
           "final_note", "final_reviewer", "final_date")
  for (cc in chr) rev[[cc]] <- as.character(rev[[cc]])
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
