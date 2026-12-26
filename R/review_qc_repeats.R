# Checks of fm_review_qc() for name groups (fm_review_export(group_repeats =
# TRUE)): where apply_to_repeats is filled, which items get the lead's
# decision on import, and which items of a group have their own decision.

# leads that apply their decision to repeats, the items that get it, the
# misplaced apply_to_repeats values and the items with their own decision;
# `on` is FALSE for a review sheet without name groups
.fm_qc_repeats <- function(rev, fl) {
  if (!"name_group" %in% names(rev))
    return(list(on = FALSE, copied = character(0)))
  ap <- rev$apply_to_repeats
  is_lead <- !is.na(rev$name_group) & rev$query_code == rev$name_group
  marked <- !is.na(ap) & ap == "1"
  leads <- unique(rev$query_code[fl$is_sel & is_lead & marked])
  mem <- rev[!is.na(rev$name_group) & rev$name_group %in% leads & !is_lead,
             c("query_code", "query_name", "name_group")]
  mem <- mem[!duplicated(mem$query_code), ]
  own <- mem$query_code %in% rev$query_code[fl$is_sel]
  dec <- .fm_qc_decision_text(rev, fl$is_sel)
  cop <- mem[!own, ]
  ow <- mem[own, ]
  list(on = TRUE, copied = cop$query_code,
       misplaced = .fm_qc_apply_misplaced(rev, fl, is_lead, ap),
       copied_tab = data.frame(query_code = cop$query_code,
                               query_name = cop$query_name,
                               copied_from = cop$name_group,
                               decision_copied = unname(dec[cop$name_group]),
                               stringsAsFactors = FALSE),
       own = data.frame(query_code = ow$query_code, query_name = ow$query_name,
                        name_group = ow$name_group,
                        own_decision = unname(dec[ow$query_code]),
                        lead_decision = unname(dec[ow$name_group]),
                        same = ifelse(dec[ow$query_code] == dec[ow$name_group],
                                      "yes", "no"),
                        stringsAsFactors = FALSE))
}

# the decision of each query with a selected row, as text: final reference
# code and name with the match code; several selected rows joined by " + "
.fm_qc_decision_text <- function(rev, is_sel) {
  s <- rev[is_sel, ]
  txt <- paste0(ifelse(is.na(s$final_ref_code), "(none)", s$final_ref_code),
                " ", ifelse(is.na(s$final_ref_name), "", s$final_ref_name),
                " (code ", s$match_code, ")")
  if (!length(txt)) return(character(0))
  unlist(tapply(txt, s$query_code, paste, collapse = " + "))
}

# rows with apply_to_repeats filled where it cannot be used, with the reason
.fm_qc_apply_misplaced <- function(rev, fl, is_lead, ap) {
  bad_value <- !is.na(ap) & !ap %in% c("0", "1")
  bad_place <- !is.na(ap) & ap == "1" & !(fl$is_sel & is_lead)
  d <- rev[bad_value | bad_place,
           c("row_no", "review_id", "query_code", "query_name", "name_group",
             "select_final", "apply_to_repeats")]
  is_lead <- is_lead[bad_value | bad_place]
  # later assignments take precedence over earlier ones
  d$problem <- rep("not the lead item of a name group", nrow(d))
  d$problem[is_lead] <- "row not selected (select_final is not 1)"
  d$problem[!d$apply_to_repeats %in% c("0", "1")] <- "value other than 0 or 1"
  rownames(d) <- NULL
  d
}

# the three checks on name groups (none without name groups)
.fm_qc_checks_repeats <- function(rp) {
  if (!isTRUE(rp$on)) return(list())
  list(
    fm_qc_check(
      "review_repeat_apply_misplaced",
      paste0("Rows with apply_to_repeats filled where it cannot be used: a ",
             "value other than 0 or 1, a row of an item that is not the ",
             "lead of a name group, or a row that is not selected."),
      rp$misplaced, level = "stop",
      action = paste0("Must be empty: put apply_to_repeats = 1 only on the ",
                      "selected row(s) of the lead item; clear it elsewhere.")),
    fm_qc_check(
      "review_repeat_own_decision",
      paste0("Items of a name group with their own decision while the lead ",
             "gives its decision to the group; the own decision is kept. ",
             "One row per item."),
      rp$own, level = "review",
      action = "Check that a different decision (same = no) is intended."),
    fm_qc_check(
      "review_repeat_copied",
      paste0("Items without a selection of their own that get the decision ",
             "of their lead item on import. One row per item."),
      rp$copied_tab, level = "info",
      action = "For information: these items count as decided."))
}
