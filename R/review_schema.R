# One definition of the fixed columns of the review sheet (#10). Read by
# fm_review_export() (order, text columns, columns that are never dropped,
# header colours), the metadata sheet (group, filled by, meaning),
# fm_review_import() and fm_review_qc() (required columns, text and integer
# columns, reviewer columns). To add a reviewer column, add one row here.
#
# Fields:
#   column     column name; `has_candidate` stands for the column named by
#              `candidate_flag` in fm_review_export()
#   group      key / evidence / reviewer (header colour and metadata group)
#   filled_by  who fills it in (metadata sheet)
#   type       "text" = read and written as text; "integer" = whole number;
#              "" = as read
#   required   a review sheet without it is not a foodmatchr review sheet
#   keep       never removed by `drop` in fm_review_export()
#   front      placed in the fixed order at the front of the review sheet
#   option     "" = always in the review sheet; "group_repeats" = only when
#              fm_review_export(group_repeats = TRUE); "prior_decisions" =
#              only when fm_review_export(prior_decisions = ...)
#   meaning    text of the metadata sheet; NA = a known package column whose
#              meaning comes from the name rules (see .fm_review_col_meaning)
#              Placeholders: {query_list}, {ref_list}, {ref_list_hint}.

.fm_col <- function(column, group, filled_by, meaning = NA_character_,
                    type = "", required = FALSE, keep = FALSE, front = FALSE,
                    option = "") {
  data.frame(column = column, group = group, filled_by = filled_by,
             type = type, required = required, keep = keep, front = front,
             option = option, meaning = meaning, stringsAsFactors = FALSE)
}

.fm_review_schema <- do.call(rbind, list(
  # ---- key columns (grey: do not edit) ----
  .fm_col("review_id", "key", "package", type = "text", required = TRUE,
          keep = TRUE, front = TRUE,
          meaning = paste0(
            "Row key: <query code>|r<rank> for a candidate row, ",
            "<query code>|manual for the manual_entry row. Used to import ",
            "the decisions: do not edit.")),
  .fm_col("round", "key", "package", required = TRUE, keep = TRUE,
          front = TRUE,
          meaning = paste0(
            "Review round of this workbook (1 = first round; later rounds ",
            "hold only the query items still open).")),
  .fm_col("row_type", "key", "package", required = TRUE, keep = TRUE,
          front = TRUE,
          meaning = paste0(
            "candidate = a reference item proposed by the matching; ",
            "manual_entry = the row to enter a reference item found by ",
            "hand, or the decision 'no match'.")),
  .fm_col("query_code", "key", "package", type = "text", front = TRUE,
          meaning = "Code of the query item ({query_list})."),
  .fm_col("query_name", "key", "package", required = TRUE, keep = TRUE,
          front = TRUE,
          meaning = "Name of the query item ({query_list})."),
  .fm_col("ref_code", "key", "package", type = "text", required = TRUE,
          keep = TRUE, front = TRUE,
          meaning = paste0("Code of the proposed reference item ({ref_list}). ",
                           "Empty on the manual_entry row.")),
  .fm_col("ref_name", "key", "package", required = TRUE, keep = TRUE,
          front = TRUE,
          meaning = paste0("Name of the proposed reference item ({ref_list}). ",
                           "Empty on the manual_entry row.")),
  .fm_col("has_candidate", "key", "package", keep = TRUE, front = TRUE,
          meaning = paste0(
            "yes = the query item has at least one proposed candidate; ",
            "no = it has none: only its manual_entry row is shown ",
            "(search by hand).")),
  .fm_col("name_group", "key", "package", type = "text", keep = TRUE,
          front = TRUE, option = "group_repeats",
          meaning = paste0(
            "Items with the same name: the query items whose names are the ",
            "same after cleaning (case, punctuation, spacing) share the ",
            "query code of their lead item (the lowest code), which comes ",
            "first. Empty when the name is not repeated.")),
  # ---- evidence (blue) ----
  .fm_col("prior_decision", "evidence", "package", type = "text", keep = TRUE,
          option = "prior_decisions",
          meaning = paste0(
            "Earlier decision for the same query name, with its match code ",
            "and source. A suggestion only: it is never selected for you, ",
            "and your match_code is the final decision. On a candidate row: ",
            "the earlier reference item is this candidate; on the manual ",
            "row: the earlier decision was unmatched. Row type ",
            "prior_suggestion: the earlier reference item was not among the ",
            "candidates and is added as an extra row.")),
  .fm_col("rank", "evidence", "package", front = TRUE,
          meaning = paste0(
            "Rank of the candidate for this query item (1 = best); ",
            "99 = the manual_entry row.")),
  .fm_col("total", "evidence", "package", front = TRUE,
          meaning = paste0(
            "Combined score used for ranking (weighted identity, form and ",
            "other scores, 0-1). It ranks candidates; it is not the ",
            "probability of a correct match.")),
  .fm_col("identity_score", "evidence", "package", front = TRUE,
          meaning = paste0(
            "How well the main food (identity) words of the two names ",
            "agree, 0-1.")),
  .fm_col("form_score", "evidence", "package", front = TRUE,
          meaning = paste0(
            "Agreement of the form facets (cooking, preservation, ",
            "physical form, processing), 0-1.")),
  .fm_col("other_score", "evidence", "package", front = TRUE,
          meaning = paste0(
            "Agreement of the other facets (part, maturity, fat, ",
            "additive), 0-1.")),
  .fm_col("form_gap", "evidence", "package", front = TRUE,
          meaning = paste0(
            "Form facets stated for the query item but not for the ",
            "reference item (e.g. 'cooking: boiled -> generic'): a match ",
            "with a form gap may get code 2.")),
  .fm_col("channel", "evidence", "package",
          meaning = paste0(
            "How the candidate was found: identity_tokens = shares a ",
            "main-food word; string_fallback = by spelling only (check ",
            "carefully).")),
  .fm_col("no_identity_candidate", "evidence", "package"),
  .fm_col("form_conflict", "evidence", "package"),
  # ---- reviewer input (orange: fill in), in the order of the sheet ----
  .fm_col("select_final", "reviewer", "reviewer", type = "integer",
          required = TRUE, keep = TRUE,
          meaning = paste0(
            "1 = this row is the final match for the query item; ",
            "0 or empty = not chosen.")),
  .fm_col("match_code", "reviewer", "reviewer", type = "integer",
          required = TRUE, keep = TRUE,
          meaning = paste0(
            "Type of match of the selected row: see the match_codes sheet ",
            "(1 exact, 2 form gap, 3 assumption, 4 proxy, ",
            "5 multi-ingredient, 9 unmatched).")),
  .fm_col("apply_to_repeats", "reviewer", "reviewer", type = "integer",
          keep = TRUE, option = "group_repeats",
          meaning = paste0(
            "Lead item of a name group only: 1 on its selected row(s) = the ",
            "other items of the group without a selection of their own get ",
            "the same decision when the workbook is imported.")),
  .fm_col("manual_ref_code", "reviewer", "reviewer", type = "text",
          required = TRUE, keep = TRUE,
          meaning = paste0("manual_entry row only: code of the reference ",
                           "item found by hand{ref_list_hint}.")),
  .fm_col("manual_ref_name", "reviewer", "reviewer", type = "text",
          meaning = "manual_entry row only: name of that reference item."),
  .fm_col("form_gap_note", "reviewer", "reviewer", type = "text",
          meaning = paste0(
            "Optional: note on a form difference (e.g. raw reference item ",
            "used for a cooked query item).")),
  .fm_col("assumption_note", "reviewer", "reviewer", type = "text",
          meaning = paste0("The assumption made (codes 3 and 4 need this or ",
                           "comment).")),
  .fm_col("comment", "reviewer", "reviewer", type = "text",
          meaning = paste0(
            "Reason for the decision (codes 3 and 4 need this or ",
            "assumption_note; optional but useful for code 9).")),
  .fm_col("reviewer", "reviewer", "reviewer", type = "text",
          meaning = "Name or initials of the reviewer."),
  .fm_col("review_date", "reviewer", "reviewer", type = "text",
          meaning = paste0("Optional: date of the decision, in any form ",
                           "(e.g. 2026-12-25).")),
  .fm_col("expert_question", "reviewer", "reviewer", type = "text",
          meaning = paste0(
            "Question for an expert (e.g. a country expert), if the ",
            "reviewer is not sure.")),
  .fm_col("expert_response", "reviewer", "expert / reviewer", type = "text",
          meaning = "The expert's answer."),
  .fm_col("final_note", "reviewer", "final reviewer", type = "text",
          meaning = paste0(
            "Final consolidated note on the decision: the reviewer's ",
            "reason and the expert's answer brought together. Carried into ",
            "the final match list; required for codes 3 and 4.")),
  .fm_col("final_reviewer", "reviewer", "final reviewer", type = "text",
          meaning = "Name or initials of the person who wrote the final note."),
  .fm_col("final_date", "reviewer", "final reviewer", type = "text",
          meaning = paste0("Optional: date of the final note, in any form ",
                           "(e.g. 2026-12-25)."))
))

# columns of the schema with a given property; `has_candidate` is replaced by
# the name of the candidate flag column
.fm_schema_cols <- function(rows, candidate_flag = "has_candidate") {
  cols <- .fm_review_schema$column[rows]
  cols[cols == "has_candidate"] <- candidate_flag
  cols
}

# columns the reviewer fills in, in the order of the review sheet
.fm_reviewer_cols <- .fm_review_schema$column[
  .fm_review_schema$group == "reviewer"]

# columns a review sheet must have (import and QC)
.fm_required_cols <- .fm_review_schema$column[.fm_review_schema$required]

# optional columns (see `option`) that are not in a review sheet `rev`: an
# option is on when its marker column is in the sheet
.fm_optional_off <- function(rev) {
  sch <- .fm_review_schema[.fm_review_schema$option != "", ]
  marker <- c(group_repeats = "name_group", prior_decisions = "prior_decision")
  sch$column[!marker[sch$option] %in% names(rev)]
}

# columns read and written as text
.fm_text_cols <- .fm_review_schema$column[.fm_review_schema$type == "text"]

# one value of the workbook's settings sheet, or NULL when the sheet or the
# setting is not there
.fm_setting <- function(file, setting) {
  if (!"settings" %in% openxlsx::getSheetNames(file)) return(NULL)
  st <- openxlsx::read.xlsx(file, sheet = "settings", colNames = TRUE)
  v <- st$value[st$setting == setting]
  if (length(v) != 1 || is.na(v) || v == "") NULL else v
}

# the same, NA when not there (older workbooks have no lexicon record)
.fm_setting_or_na <- function(file, setting) {
  if (!file.exists(file)) return(NA_character_)
  v <- .fm_setting(file, setting)
  if (is.null(v) || identical(v, "NULL")) NA_character_ else v
}

# checks a review sheet read by fm_review_import() or fm_review_qc():
# * stops when a required column is missing (not a review sheet);
# * a message when the workbook was written by a newer foodmatchr;
# * a message naming reviewer columns that are not in the sheet (older
#   workbook, or column deleted by hand); they are treated as empty.
#   Columns removed on purpose at export (`drop`) are not reported.
.fm_check_review_sheet <- function(rev, file, fn) {
  miss <- setdiff(.fm_required_cols, names(rev))
  if (length(miss))
    stop("Not a foodmatchr review sheet; missing: ", toString(miss),
         call. = FALSE)
  v <- .fm_setting(file, "foodmatchr_version")
  ok <- !is.null(v) && !is.na(suppressWarnings(numeric_version(
    v, strict = FALSE)))
  if (ok && numeric_version(v) > utils::packageVersion("foodmatchr"))
    message(fn, ": ", basename(file), " was written by foodmatchr ", v,
            ", newer than the installed ", utils::packageVersion("foodmatchr"),
            "; update foodmatchr if columns are not recognised.")
  absent <- setdiff(.fm_reviewer_cols, c(names(rev), .fm_optional_off(rev)))
  exported <- .fm_setting(file, "review_columns")
  if (!is.null(exported))
    absent <- intersect(absent, strsplit(exported, ",", fixed = TRUE)[[1]])
  if (length(absent))
    message(fn, ": ", basename(file), ": column(s) not in the review sheet ",
            "(older workbook, or deleted), treated as empty: ",
            toString(absent))
  invisible(NULL)
}
