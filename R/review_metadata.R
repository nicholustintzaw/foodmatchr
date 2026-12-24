# Metadata sheet of the review workbook (fm_review_export): what the workbook
# is for, the two lists, each sheet, and the meaning of every column, for
# reviewers who have not used the package.

# meaning of a review-sheet column: c(group, filled_by, meaning)
.fm_review_col_meaning <- function(nm, candidate_flag, ql, rl, ref_list_sheet,
                                   has_rl, column_notes) {
  facet_words <- c(identity = "main food (identity)",
                   cooking = "cooking method", preservation = "preservation",
                   physical = "physical form", processing = "processing",
                   part = "part of the plant or animal",
                   maturity = "maturity", fat = "fat level",
                   additive = "additive (sugar, salt, ...)",
                   implied = "implied facets", descriptor = "descriptor tags")
  fixed <- list(
    review_id = c(
      "key", "package",
      paste0("Row key: <query code>|r<rank> for a candidate row, ",
             "<query code>|manual for the manual_entry row. Used to import ",
             "the decisions: do not edit.")),
    round = c(
      "key", "package",
      paste0("Review round of this workbook (1 = first round; later rounds ",
             "hold only the query items still open).")),
    row_type = c(
      "key", "package",
      paste0("candidate = a reference item proposed by the matching; ",
             "manual_entry = the row to enter a reference item found by ",
             "hand, or the decision 'no match'.")),
    query_code = c("key", "package",
                   paste0("Code of the query item (", ql, ").")),
    query_name = c("key", "package",
                   paste0("Name of the query item (", ql, ").")),
    ref_code = c("key", "package",
                 paste0("Code of the proposed reference item (", rl,
                        "). Empty on the manual_entry row.")),
    ref_name = c("key", "package",
                 paste0("Name of the proposed reference item (", rl,
                        "). Empty on the manual_entry row.")),
    rank = c(
      "evidence", "package",
      paste0("Rank of the candidate for this query item (1 = best); ",
             "99 = the manual_entry row.")),
    total = c(
      "evidence", "package",
      paste0("Combined score used for ranking (weighted identity, form and ",
             "other scores, 0-1). It ranks candidates; it is not the ",
             "probability of a correct match.")),
    identity_score = c(
      "evidence", "package",
      paste0("How well the main food (identity) words of the two names ",
             "agree, 0-1.")),
    form_score = c(
      "evidence", "package",
      paste0("Agreement of the form facets (cooking, preservation, ",
             "physical form, processing), 0-1.")),
    other_score = c(
      "evidence", "package",
      paste0("Agreement of the other facets (part, maturity, fat, ",
             "additive), 0-1.")),
    form_gap = c(
      "evidence", "package",
      paste0("Form facets stated for the query item but not for the ",
             "reference item (e.g. 'cooking: boiled -> generic'): a match ",
             "with a form gap may get code 2.")),
    channel = c(
      "evidence", "package",
      paste0("How the candidate was found: identity_tokens = shares a ",
             "main-food word; string_fallback = by spelling only (check ",
             "carefully).")),
    select_final = c(
      "reviewer", "reviewer",
      paste0("1 = this row is the final match for the query item; ",
             "0 or empty = not chosen.")),
    match_code = c(
      "reviewer", "reviewer",
      paste0("Type of match of the selected row: see the match_codes sheet ",
             "(1 exact, 2 form gap, 3 assumption, 4 proxy, ",
             "5 multi-ingredient, 9 unmatched).")),
    manual_ref_code = c(
      "reviewer", "reviewer",
      paste0("manual_entry row only: code of the reference item found by hand",
             if (has_rl) paste0(" (first column of the ", ref_list_sheet,
                                " sheet; drop-down)") else "", ".")),
    manual_ref_name = c(
      "reviewer", "reviewer",
      "manual_entry row only: name of that reference item."),
    form_gap_note = c(
      "reviewer", "reviewer",
      paste0("Optional: note on a form difference (e.g. raw reference item ",
             "used for a cooked query item).")),
    assumption_note = c(
      "reviewer", "reviewer",
      "The assumption made (codes 3 and 4 need this or comment)."),
    comment = c(
      "reviewer", "reviewer",
      paste0("Reason for the decision (codes 3 and 4 need this or ",
             "assumption_note; optional but useful for code 9).")),
    expert_question = c(
      "reviewer", "reviewer",
      paste0("Question for an expert (e.g. a country expert), if the ",
             "reviewer is not sure.")),
    expert_response = c("reviewer", "expert / reviewer",
                        "The expert's answer."),
    final_note = c(
      "reviewer", "final reviewer",
      paste0("Final consolidated note on the decision: the reviewer's ",
             "reason and the expert's answer brought together. Carried into ",
             "the final match list; required for codes 3 and 4.")),
    final_reviewer = c(
      "reviewer", "final reviewer",
      "Name or initials of the person who wrote the final note."),
    final_date = c("reviewer", "final reviewer",
                   "Date of the final note (YYYY-MM-DD)."),
    reviewer = c("reviewer", "reviewer", "Name or initials of the reviewer."),
    review_date = c("reviewer", "reviewer",
                    "Date of the decision (YYYY-MM-DD)."))
  fixed[[candidate_flag]] <- c(
    "key", "package",
    paste0("yes = the query item has at least one proposed candidate; ",
           "no = it has none: only its manual_entry row is shown ",
           "(search by hand)."))
  if (!is.null(column_notes) && nm %in% names(column_notes)) {
    g <- if (!is.null(fixed[[nm]])) fixed[[nm]][1:2] else
      c("information", "package")
    return(c(g, unname(column_notes[[nm]])))
  }
  if (!is.null(fixed[[nm]])) return(fixed[[nm]][1:3])
  if (grepl("^state_", nm)) {
    f <- sub("^state_", "", nm)
    return(c("evidence", "package",
             paste0("Comparison of the ",
                    if (!is.null(facet_words[f]) &&
                          !is.na(facet_words[f])) facet_words[[f]] else f,
                    ": match, conflict, ref_not_stated (query states it, ",
                    "reference is generic), query_not_stated or ",
                    "both_not_stated.")))
  }
  if (grepl("^(q|r)_", nm) &&
        sub("^(q|r)_", "", nm) %in% names(facet_words)) {
    side <- if (startsWith(nm, "q_")) "query" else "reference"
    return(c("evidence", "package",
             paste0("Words of the ", side, " name read as ",
                    facet_words[[sub("^(q|r)_", "", nm)]],
                    " (empty = not stated).")))
  }
  if (startsWith(nm, "query_")) return(c(
    "information", "package",
    paste0("Extra information about the query item (", ql, "): ",
           sub("^query_", "", nm), ".")))
  if (startsWith(nm, "ref_")) return(c(
    "information", "package",
    paste0("Extra information about the reference item (", rl, "): ",
           sub("^ref_", "", nm), ".")))
  c("information", "package", "Column added by the workflow script.")
}

.fm_write_metadata <- function(wb, rev, ref_list, ref_list_sheet, ql, rl,
                               candidate_flag, key_cols,
                               column_notes, round, has_codes) {
  has_rl <- !is.null(ref_list)
  title <- openxlsx::createStyle(textDecoration = "bold", fontSize = 13)
  hdr <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#D9D9D9",
                               wrapText = TRUE)
  wrap <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  # writes one titled table starting at row r and returns the next free row
  put <- function(r, head, d) {
    openxlsx::writeData(wb, "metadata", head, startRow = r, startCol = 1)
    openxlsx::addStyle(wb, "metadata", title, rows = r, cols = 1)
    openxlsx::writeData(wb, "metadata", d, startRow = r + 1, startCol = 1)
    openxlsx::addStyle(wb, "metadata", hdr, rows = r + 1, cols = seq_along(d))
    openxlsx::addStyle(wb, "metadata", wrap, rows = r + 1 + seq_len(nrow(d)),
                       cols = seq_along(d), gridExpand = TRUE)
    r + nrow(d) + 3
  }
  r <- 1

  r <- put(r, "About this workbook", data.frame(item = c(
    "Purpose", "Query list", "Reference list", "Candidate", "Manual row",
    "Decision", "Review round", "Made by"),
    meaning = c(
      paste0("Manual review of proposed matches between two lists of food ",
             "items: for each query item, choose the reference item that ",
             "represents it (or record that none does)."),
      paste0(ql, ": the items that need a match (one block of rows per ",
             "query item in the review sheet)."),
      paste0(rl, ": the items the query items can be matched to."),
      paste0("A reference item proposed for a query item by the matching, ",
             "ranked by its scores (rank 1 = best)."),
      paste0("The manual_entry row at the end of each block: to enter a ",
             "reference item that is not among the candidates (a better ",
             "match or a proxy), or the decision 'no match' (code 9)."),
      paste0("select_final = 1 on the chosen row plus a match_code; the ",
             "decisions are read back by code, so do not edit the grey key ",
             "columns or rename the sheets."),
      paste0("This is round ", round, ". Query items left open ",
             "(select_final empty) come back in the next round."),
      paste0("foodmatchr R package (fm_review_export); see the settings ",
             "sheet for the matching settings and date.")),
    stringsAsFactors = FALSE))

  sheets <- c("metadata", "instructions", "review",
              if (has_codes) "match_codes", if (has_rl) ref_list_sheet,
              "settings")
  what <- c(
    metadata = paste0("This sheet: the two lists, each sheet and the ",
                      "meaning of every column."),
    instructions = "How to fill in the review sheet, step by step.",
    review = paste0("The working sheet: one block per query item ",
                    "(candidate rows + one manual_entry row). Reviewers ",
                    "fill in the orange columns."),
    match_codes = paste0("The match codes for the match_code column, with ",
                         "their meaning."),
    settings = paste0("Matching settings, review round, export date and ",
                      "package version (for the record; do not edit)."))
  what[ref_list_sheet] <- paste0("The full ", rl, ": search it for a manual ",
                                 "or proxy match; its first column is the ",
                                 "code to enter in manual_ref_code.")
  r <- put(r, "Sheets", data.frame(sheet = sheets,
                                   content = unname(what[sheets]),
                                   stringsAsFactors = FALSE))

  m <- t(vapply(names(rev), .fm_review_col_meaning, character(3),
                candidate_flag = candidate_flag, ql = ql, rl = rl,
                ref_list_sheet = ref_list_sheet, has_rl = has_rl,
                column_notes = column_notes))
  grp_lab <- c(key = "key (grey: do not edit)",
               reviewer = "reviewer (orange: fill in)",
               evidence = "evidence (blue)", information = "information (blue)")
  r <- put(r, "Columns of the review sheet",
           data.frame(column = names(rev), meaning = m[, 3],
                      group = unname(grp_lab[m[, 1]]),
                      filled_by = m[, 2], stringsAsFactors = FALSE))
  if (has_rl) {
    rm <- vapply(names(ref_list), function(nm)
      if (!is.null(column_notes) && nm %in% names(column_notes))
        unname(column_notes[[nm]]) else
        if (nm == names(ref_list)[1])
          "Reference code: the value to enter in manual_ref_code." else
        if (nm %in% c("name", "name_en"))
          "Name of the reference item (English)." else
        if (nm == "name_local")
          "Name of the reference item in the local language." else
          "Reference list column.", "")
    put(r, paste0("Columns of the ", ref_list_sheet, " sheet"),
        data.frame(column = names(ref_list), meaning = unname(rm),
                   stringsAsFactors = FALSE))
  }
  openxlsx::setColWidths(wb, "metadata", cols = 1:4,
                         widths = c(26, 110, 26, 12))
  invisible(NULL)
}
