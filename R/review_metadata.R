# Metadata sheet of the review workbook (fm_review_export): what the workbook
# is for, the two lists, each sheet, and the meaning of every column, for
# reviewers who have not used the package.

.fm_facet_words <- c(identity = "main food (identity)",
                     cooking = "cooking method", preservation = "preservation",
                     physical = "physical form", processing = "processing",
                     part = "part of the plant or animal",
                     maturity = "maturity", fat = "fat level",
                     additive = "additive (sugar, salt, ...)",
                     implied = "implied facets", descriptor = "descriptor tags")

# meaning of a review-sheet column: c(group, filled_by, meaning)
.fm_review_col_meaning <- function(nm, candidate_flag, ql, rl, ref_list_sheet,
                                   has_rl, column_notes) {
  fixed_row <- .fm_schema_meaning(nm, candidate_flag, ql, rl, ref_list_sheet,
                                  has_rl)
  if (!is.null(column_notes) && nm %in% names(column_notes)) {
    g <- if (!is.null(fixed_row)) fixed_row[1:2] else
      c("information", "package")
    return(c(g, unname(column_notes[[nm]])))
  }
  if (!is.null(fixed_row)) return(fixed_row)
  .fm_pattern_meaning(nm, ql, rl)
}

# fixed columns: group, filled by and meaning from the review schema (NULL for
# a column not in the schema)
.fm_schema_meaning <- function(nm, candidate_flag, ql, rl, ref_list_sheet,
                               has_rl) {
  sch <- .fm_review_schema[!is.na(.fm_review_schema$meaning), ]
  key <- if (nm == candidate_flag) "has_candidate" else
    if (nm == "has_candidate") "" else nm
  i <- match(key, sch$column)
  if (is.na(i)) return(NULL)
  hint <- if (has_rl) paste0(" (first column of the ", ref_list_sheet,
                             " sheet; drop-down)") else ""
  txt <- sch$meaning[i]
  txt <- gsub("{query_list}", ql, txt, fixed = TRUE)
  txt <- gsub("{ref_list}", rl, txt, fixed = TRUE)
  txt <- gsub("{ref_list_hint}", hint, txt, fixed = TRUE)
  c(sch$group[i], sch$filled_by[i], txt)
}

# other columns, by their name pattern: facet comparison (state_), facet
# words (q_, r_), extra information (query_, ref_) or added by the workflow
.fm_pattern_meaning <- function(nm, ql, rl) {
  facet <- sub("^(state|q|r)_", "", nm)
  word <- if (facet %in% names(.fm_facet_words)) .fm_facet_words[[facet]] else
    facet
  if (grepl("^state_", nm))
    return(c("evidence", "package",
             paste0("Comparison of the ", word,
                    ": match, conflict, ref_not_stated (query states it, ",
                    "reference is generic), query_not_stated or ",
                    "both_not_stated.")))
  if (grepl("^(q|r)_", nm) && facet %in% names(.fm_facet_words))
    return(c("evidence", "package",
             paste0("Words of the ",
                    if (startsWith(nm, "q_")) "query" else "reference",
                    " name read as ", word, " (empty = not stated).")))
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

# meaning of a column of the reference-list sheet
.fm_ref_col_meaning <- function(nm, first, column_notes) {
  if (!is.null(column_notes) && nm %in% names(column_notes))
    return(unname(column_notes[[nm]]))
  if (nm == first)
    return("Reference code: the value to enter in manual_ref_code.")
  if (nm %in% c("name", "name_en"))
    return("Name of the reference item (English).")
  if (nm == "name_local")
    return("Name of the reference item in the local language.")
  "Reference list column."
}

# writes one titled table on the metadata sheet starting at row r and returns
# the next free row
.fm_meta_put <- function(wb, r, head, d) {
  openxlsx::writeData(wb, "metadata", head, startRow = r, startCol = 1)
  openxlsx::addStyle(wb, "metadata",
                     openxlsx::createStyle(textDecoration = "bold",
                                           fontSize = 13),
                     rows = r, cols = 1)
  openxlsx::writeData(wb, "metadata", d, startRow = r + 1, startCol = 1)
  openxlsx::addStyle(wb, "metadata", .fm_hdr_style("#D9D9D9"), rows = r + 1,
                     cols = seq_along(d))
  openxlsx::addStyle(wb, "metadata",
                     openxlsx::createStyle(wrapText = TRUE, valign = "top"),
                     rows = r + 1 + seq_len(nrow(d)),
                     cols = seq_along(d), gridExpand = TRUE)
  r + nrow(d) + 3
}

.fm_meta_about <- function(ql, rl, round) {
  data.frame(item = c(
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
    stringsAsFactors = FALSE)
}

.fm_meta_sheets <- function(rl, ref_list_sheet, has_rl, has_codes) {
  sheets <- .fm_export_sheets(has_codes, has_rl, ref_list_sheet)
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
  data.frame(sheet = sheets, content = unname(what[sheets]),
             stringsAsFactors = FALSE)
}

.fm_meta_columns <- function(rev, candidate_flag, ql, rl, ref_list_sheet,
                             has_rl, column_notes) {
  m <- t(vapply(names(rev), .fm_review_col_meaning, character(3),
                candidate_flag = candidate_flag, ql = ql, rl = rl,
                ref_list_sheet = ref_list_sheet, has_rl = has_rl,
                column_notes = column_notes))
  grp_lab <- c(key = "key (grey: do not edit)",
               reviewer = "reviewer (orange: fill in)",
               evidence = "evidence (blue)", information = "information (blue)")
  data.frame(column = names(rev), meaning = m[, 3],
             group = unname(grp_lab[m[, 1]]),
             filled_by = m[, 2], stringsAsFactors = FALSE)
}

.fm_write_metadata <- function(wb, rev, ref_list, ref_list_sheet, ql, rl,
                               candidate_flag, key_cols,
                               column_notes, round, has_codes) {
  has_rl <- !is.null(ref_list)
  r <- .fm_meta_put(wb, 1, "About this workbook", .fm_meta_about(ql, rl, round))
  r <- .fm_meta_put(wb, r, "Sheets",
                    .fm_meta_sheets(rl, ref_list_sheet, has_rl, has_codes))
  r <- .fm_meta_put(wb, r, "Columns of the review sheet",
                    .fm_meta_columns(rev, candidate_flag, ql, rl,
                                     ref_list_sheet, has_rl, column_notes))
  if (has_rl) {
    rm <- vapply(names(ref_list), .fm_ref_col_meaning, "",
                 first = names(ref_list)[1], column_notes = column_notes)
    .fm_meta_put(wb, r, paste0("Columns of the ", ref_list_sheet, " sheet"),
                 data.frame(column = names(ref_list), meaning = unname(rm),
                            stringsAsFactors = FALSE))
  }
  openxlsx::setColWidths(wb, "metadata", cols = 1:4,
                         widths = c(26, 110, 26, 12))
  invisible(NULL)
}
