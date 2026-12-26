# Internal steps of fm_review_export(): build the rows of the review sheet,
# then write each sheet of the workbook. The column definitions are in
# review_schema.R and the metadata sheet in review_metadata.R.

.fm_check_export_args <- function(x, file, overwrite, list_labels,
                                  ref_list_sheet) {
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
  invisible(TRUE)
}

# candidate rows plus one manual_entry row per query item (also for the
# items with no identity match), with the candidate flag
.fm_review_rows <- function(x, candidate_flag) {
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
  rev
}

# name groups (group_repeats): query items whose names are the same after
# fm_clean() get the code of their lead item (the lowest code) in
# `name_group`; empty (NA) for a name that is not repeated
.fm_name_groups <- function(rev) {
  it <- rev[!duplicated(rev$query_code), c("query_code", "query_name")]
  key <- fm_clean(it$query_name)
  n <- as.integer(stats::ave(seq_along(key), key, FUN = length))
  lead <- stats::ave(it$query_code, key, FUN = function(v) sort(v)[1])
  i <- match(rev$query_code, it$query_code)
  rev$name_group <- ifelse(n[i] > 1, lead[i], NA_character_)
  rev
}

# drop the query items already decided in the decision log
.fm_drop_decided <- function(rev, decision_log, include_decided) {
  if (is.null(decision_log) || include_decided) return(rev)
  cur <- fm_current_decisions(decision_log)
  done <- cur$query_code[cur$status == "decided"]
  rev[!rev$query_code %in% done, ]
}

# add the columns of `info` (other than the names) with a prefix, matched on
# the code column `key` of the review rows
.fm_add_info <- function(rev, info, key, prefix) {
  stopifnot("code" %in% names(info))
  extra <- info[, setdiff(names(info), c("name", "name_en")), drop = FALSE]
  names(extra)[names(extra) != "code"] <-
    paste0(prefix, names(extra)[names(extra) != "code"])
  cbind(rev, extra[match(rev[[key]], as.character(extra$code)),
                   setdiff(names(extra), "code"), drop = FALSE])
}

.fm_key_cols <- function(candidate_flag) {
  sch <- .fm_review_schema
  .fm_schema_cols(sch$group == "key" & sch$front, candidate_flag)
}

# sort (the items of a name group right after their lead), add round,
# review_id and the empty reviewer columns, then put the columns in schema
# order (and apply `drop` and `col_order`)
.fm_arrange_review <- function(rev, round, candidate_flag, drop, col_order) {
  lead <- if ("name_group" %in% names(rev))
    ifelse(is.na(rev$name_group), rev$query_code, rev$name_group) else
      rev$query_code
  rev <- rev[order(lead, rev$query_code, rev$rank), ]
  rev$round <- as.character(round)
  rev$review_id <- .fm_review_ids(rev)
  for (cc in setdiff(.fm_reviewer_cols, .fm_optional_off(rev)))
    rev[[cc]] <- NA_character_
  sch <- .fm_review_schema
  key_cols <- .fm_key_cols(candidate_flag)
  front <- c(key_cols,
             .fm_schema_cols(sch$option == "prior_decisions"),
             setdiff(grep("^(query|ref)_", names(rev), value = TRUE), key_cols),
             .fm_schema_cols(sch$group == "evidence" & sch$front),
             .fm_reviewer_cols)
  front <- intersect(front, names(rev))
  rev <- rev[, c(front, setdiff(names(rev), front))]
  for (cc in intersect(.fm_text_cols, names(rev)))
    rev[[cc]] <- as.character(rev[[cc]])
  rev <- .fm_drop_cols(rev, drop, candidate_flag)
  if (length(col_order))
    rev <- rev[, c(intersect(col_order, names(rev)),
                   setdiff(names(rev), col_order)), drop = FALSE]
  rownames(rev) <- NULL
  rev
}

# review_id: <query code>|r<rank> for a candidate row, |manual for the
# manual row, |prior1, |prior2, ... for the prior_suggestion rows
.fm_review_ids <- function(rev) {
  sfx <- paste0("r", rev$rank)
  sfx[rev$row_type == "manual_entry"] <- "manual"
  pr <- rev$row_type == "prior_suggestion"
  if (any(pr))
    sfx[pr] <- paste0("prior", stats::ave(seq_len(sum(pr)), rev$query_code[pr],
                                          FUN = seq_along))
  paste(rev$query_code, sfx, sep = "|")
}

# drop the columns matching the regular expressions in `drop`, except the
# always-kept columns (with a warning)
.fm_drop_cols <- function(rev, drop, candidate_flag) {
  if (!length(drop)) return(rev)
  keep_always <- .fm_schema_cols(.fm_review_schema$keep, candidate_flag)
  hit <- Reduce(
    `|`,
    lapply(drop, function(p) grepl(paste0("^(", p, ")$"), names(rev))),
    FALSE)
  if (any(hit & names(rev) %in% keep_always))
    warning("drop: always-kept columns not dropped: ",
            toString(names(rev)[hit & names(rev) %in% keep_always]),
            call. = FALSE)
  rev[, !hit | names(rev) %in% keep_always, drop = FALSE]
}

# query_code of each row, also when that column is dropped
.fm_item_of_row <- function(rev) sub("[|][^|]*$", "", rev$review_id)

.fm_export_sheets <- function(has_codes, has_rl, ref_list_sheet) {
  c("metadata", "instructions", "review", if (has_codes) "match_codes",
    if (has_rl) ref_list_sheet, "settings")
}

.fm_hdr_style <- function(fill) {
  openxlsx::createStyle(textDecoration = "bold", fgFill = fill,
                        wrapText = TRUE)
}

# position of the named columns in the review sheet (absent ones left out)
.fm_col_of <- function(rev, nm) {
  i <- match(nm, names(rev))
  i[!is.na(i)]
}

# review sheet: data, header colours, shading of alternate items, manual rows
# in italics and the select_final drop-down
.fm_write_review_sheet <- function(wb, rev, key_cols) {
  openxlsx::writeData(wb, "review", rev, withFilter = TRUE)
  openxlsx::addStyle(wb, "review", .fm_hdr_style("#DDEBF7"), rows = 1,
                     cols = seq_along(rev))
  openxlsx::addStyle(wb, "review", .fm_hdr_style("#D9D9D9"), rows = 1,
                     cols = .fm_col_of(rev, key_cols))
  openxlsx::addStyle(wb, "review", .fm_hdr_style("#FCE4B6"), rows = 1,
                     cols = .fm_col_of(rev, .fm_reviewer_cols))
  grp <- cumsum(!duplicated(.fm_item_of_row(rev))) %% 2 == 0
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
  if (nrow(rev))
    openxlsx::dataValidation(wb, "review",
                             cols = .fm_col_of(rev, "select_final"),
                             rows = 2:(nrow(rev) + 1), type = "list",
                             value = '"0,1"')
  invisible(wb)
}

# match_codes sheet and the match_code drop-down that points to it
.fm_write_codes_sheet <- function(wb, rev) {
  codes <- fm_match_codes()
  openxlsx::writeData(wb, "match_codes", codes)
  openxlsx::addStyle(wb, "match_codes", .fm_hdr_style("#DDEBF7"), rows = 1,
                     cols = seq_along(codes))
  openxlsx::setColWidths(wb, "match_codes", cols = 1:3, widths = c(8, 28, 80))
  openxlsx::dataValidation(wb, "review", cols = .fm_col_of(rev, "match_code"),
                           rows = 2:(nrow(rev) + 1), type = "list",
                           value = paste0("'match_codes'!$A$2:$A$",
                                          nrow(codes) + 1))
  invisible(wb)
}

# reference-list sheet and the manual_ref_code drop-down that points to it
.fm_write_ref_list_sheet <- function(wb, rev, ref_list, ref_list_sheet) {
  openxlsx::writeData(wb, ref_list_sheet, ref_list, withFilter = TRUE)
  openxlsx::addStyle(wb, ref_list_sheet, .fm_hdr_style("#DDEBF7"), rows = 1,
                     cols = seq_along(ref_list))
  openxlsx::freezePane(wb, ref_list_sheet, firstRow = TRUE)
  openxlsx::setColWidths(wb, ref_list_sheet, cols = seq_along(ref_list),
                         widths = "auto")
  if (nrow(rev))
    openxlsx::dataValidation(wb, "review",
                             cols = .fm_col_of(rev, "manual_ref_code"),
                             rows = 2:(nrow(rev) + 1), type = "list",
                             value = paste0("'", ref_list_sheet, "'!$A$2:$A$",
                                            nrow(ref_list) + 1))
  invisible(wb)
}

# frozen panes and column widths of the review sheet
.fm_review_sheet_layout <- function(wb, rev) {
  openxlsx::freezePane(wb, "review", firstActiveRow = 2,
                       firstActiveCol = .fm_col_of(rev, "ref_name") + 1)
  openxlsx::setColWidths(wb, "review",
                         cols = .fm_col_of(rev, c("query_name", "ref_name")),
                         widths = 40)
  openxlsx::setColWidths(wb, "review",
                         cols = .fm_col_of(rev, c("comment", "form_gap")),
                         widths = 30)
  invisible(wb)
}

# lines of the instructions sheet; ref_list_sheet is NULL when the workbook
# has no reference-list sheet; `cols` (the review sheet columns) adds the lines
# on name groups and on earlier decisions when those columns are present
.fm_instruction_lines <- function(ql, rl, candidate_flag,
                                  ref_list_sheet = NULL, cols = character()) {
  rs <- if (!is.null(ref_list_sheet)) paste0(" (pick it from the ",
                                             ref_list_sheet, " sheet)") else ""
  c(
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
    "Rows with select_final = 0 or empty are not imported as decisions.",
    .fm_instruction_options(cols))
}

# instruction lines for the optional columns present in the review sheet
.fm_instruction_options <- function(cols) {
  c(
    if ("name_group" %in% cols) c(
      paste0("Same name, several items (name_group filled): decide the lead ",
             "item (its code is the name_group; it comes first) and put ",
             "apply_to_repeats = 1 on its selected row(s). The other items ",
             "of the group without a selection then get the same decision ",
             "when the workbook is imported."),
      paste0("An item of a name group that needs a different decision: ",
             "decide it on its own rows; its own decision is kept.")),
    if ("prior_decision" %in% cols)
      paste0("prior_decision filled: an earlier decision for the same ",
             "name, a suggestion only. To take it, select its row (the ",
             "labelled candidate row or the prior_suggestion row) and give ",
             "your own match_code; you may also choose another row."))
}

# one setting as text: NULL, a value, or name=value pairs
.fm_setting_text <- function(v) {
  if (is.null(v)) return("NULL")
  paste(names(v), v, sep = ifelse(is.null(names(v)), "", "="),
        collapse = ", ")
}

# settings sheet: the matching settings, then the export settings
.fm_settings_table <- function(settings, rev, round, ql, rl, ref_list_sheet,
                               candidate_flag) {
  data.frame(
    setting = c(names(settings), "review_round", "exported_at", "query_list",
                "reference_list", "reference_list_sheet", "candidate_flag",
                "foodmatchr_version", "review_columns"),
    value = c(vapply(settings, .fm_setting_text, ""),
              as.character(round), format(Sys.time(), "%Y-%m-%d %H:%M"), ql, rl,
              ref_list_sheet, candidate_flag,
              as.character(utils::packageVersion("foodmatchr")),
              paste(names(rev), collapse = ",")))
}
