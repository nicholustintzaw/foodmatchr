# Internal steps of fm_review_import() and fm_review_consolidate(): check the
# selected rows of each query item, turn them into decision-log rows, and
# combine the rounds.

# query_code (also when dropped), absent reviewer columns as empty, text
# columns as character and select_final / match_code as integer
.fm_import_prepare <- function(rev) {
  if (!"query_code" %in% names(rev))
    rev$query_code <- sub("[|][^|]*$", "", as.character(rev$review_id))
  for (cc in setdiff(.fm_reviewer_cols, names(rev))) rev[[cc]] <- NA
  for (cc in .fm_text_cols) rev[[cc]] <- as.character(rev[[cc]])
  rev$select_final <- suppressWarnings(as.integer(rev$select_final))
  rev$match_code <- suppressWarnings(as.integer(rev$match_code))
  rev
}

# reasons why the selected rows `s` of one query item cannot be imported
# (character(0) when they can). Match codes can be empty (NA): %in% treats NA
# as "no", where == would give NA.
.fm_import_errors <- function(s, allow_multi) {
  codes <- fm_match_codes()
  err <- character(0)
  if (anyNA(s$match_code) || !all(s$match_code %in% codes$code))
    err <- c(err, "missing or invalid match_code")
  if (!allow_multi && nrow(s) > 1 &&
      !all(s$match_code %in% 5)) # nolint: scalar_in_linter.
    err <- c(err, "several rows selected without match_code 5")
  man_bad <- s$row_type == "manual_entry" & .fm_blank(s$manual_ref_code) &
    !(s$match_code %in% 9) # nolint: scalar_in_linter.
  if (any(man_bad))
    err <- c(err, "manual row selected without manual_ref_code")
  needs_note <- s$match_code %in% c(3, 4) & .fm_blank(s$comment) &
    .fm_blank(s$assumption_note)
  if (any(needs_note))
    err <- c(err, "code 3/4 without comment or assumption_note")
  needs_final <- s$match_code %in% c(3, 4) & .fm_blank(s$final_note)
  if (any(needs_final)) err <- c(err, "code 3/4 without final_note")
  err
}

# import status of every query item, and the rows that can be imported
.fm_import_selected <- function(rev, allow_multi) {
  sel <- rev[!is.na(rev$select_final) & rev$select_final == 1, ]
  report <- data.frame(query_code = unique(rev$query_code), status = "open",
                       reason = "no selection", stringsAsFactors = FALSE)
  ok_rows <- list()
  for (q in unique(sel$query_code)) {
    s <- sel[sel$query_code == q, ]
    err <- .fm_import_errors(s, allow_multi)
    i <- report$query_code == q
    report$status[i] <- if (length(err)) "error" else "imported"
    report$reason[i] <- paste(err, collapse = "; ")
    if (!length(err)) ok_rows[[q]] <- s
  }
  list(report = report,
       new = if (length(ok_rows)) do.call(rbind, ok_rows) else sel[0, ])
}

# final reference item: the manual code on manual rows, none for unmatched
.fm_import_final_ref <- function(new) {
  if (!nrow(new)) return(new)
  is_man <- new$row_type == "manual_entry"
  new$ref_code[is_man] <- new$manual_ref_code[is_man]
  new$ref_name[is_man] <-
    if ("manual_ref_name" %in% names(new)) new$manual_ref_name[is_man] else NA
  um <- new$match_code %in% 9 # nolint: scalar_in_linter. NA-safe
  new$ref_code[um] <- NA; new$ref_name[um] <- NA
  new
}

# decision-log rows of the imported rows
.fm_import_log_rows <- function(new, reference_version, file) {
  codes <- fm_match_codes()
  data.frame(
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
}

# consolidation: stop when the QC of a workbook has stop-level rows (other
# than items with no decision, which are checked over all rounds)
.fm_consolidate_qc <- function(f, groups, ref_codes, ref_list_sheet,
                               whole_level) {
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
  invisible(TRUE)
}

# consolidation: import the workbooks in order into one log; also returns the
# import reports and every query item of the review sheets
.fm_consolidate_import <- function(files, reference_version, allow_multi) {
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
  list(log = log, report = report, all_q = all_q)
}

# consolidation: group status over all rounds
.fm_consolidate_status <- function(all_q, dec, groups, whole_level) {
  qs <- all_q[!duplicated(all_q$query_code), ]
  g <- .fm_assign_groups(qs$query_code, groups)
  qs$group <- g$group; qs$level <- g$level
  qs$n_selected <- as.integer(
    table(factor(dec$query_code, levels = qs$query_code))[qs$query_code])
  qs$answered <- qs$n_selected > 0
  .fm_group_status(qs, whole_level)
}

# consolidation: final decisions with group, level and number of reference
# items, sorted
.fm_consolidate_decisions <- function(dec, groups) {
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
  dec
}
