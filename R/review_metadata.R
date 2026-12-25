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
  # fixed columns: group, filled by and meaning from the review schema
  sch <- .fm_review_schema[!is.na(.fm_review_schema$meaning), ]
  key <- if (nm == candidate_flag) "has_candidate" else
    if (nm == "has_candidate") "" else nm
  i <- match(key, sch$column)
  fixed_row <- if (is.na(i)) NULL else {
    txt <- sch$meaning[i]
    txt <- gsub("{query_list}", ql, txt, fixed = TRUE)
    txt <- gsub("{ref_list}", rl, txt, fixed = TRUE)
    hint <- if (has_rl) paste0(" (first column of the ", ref_list_sheet,
                               " sheet; drop-down)") else ""
    txt <- gsub("{ref_list_hint}", hint, txt, fixed = TRUE)
    c(sch$group[i], sch$filled_by[i], txt)
  }
  if (!is.null(column_notes) && nm %in% names(column_notes)) {
    g <- if (!is.null(fixed_row)) fixed_row[1:2] else
      c("information", "package")
    return(c(g, unname(column_notes[[nm]])))
  }
  if (!is.null(fixed_row)) return(fixed_row)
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
