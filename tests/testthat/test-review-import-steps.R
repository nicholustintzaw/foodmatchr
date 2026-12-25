# Unit tests for the internal steps of fm_review_import() and
# fm_review_consolidate() (review_import.R).

# selected rows of one query item, as read from the review sheet
sel_rows <- function(match_code, row_type = "candidate",
                     manual_ref_code = NA, comment = NA, final_note = NA) {
  n <- length(match_code)
  data.frame(query_code = rep("A", n), row_type = row_type,
             match_code = match_code, manual_ref_code = manual_ref_code,
             comment = comment, assumption_note = NA, final_note = final_note,
             stringsAsFactors = FALSE)
}

test_that("prepare: query_code, absent columns and integer codes", {
  # required columns are checked before (.fm_check_review_sheet)
  rev <- .fm_import_prepare(data.frame(review_id = c("A|r1", "B|manual"),
                                       row_type = "candidate",
                                       query_name = c("a", "b"),
                                       ref_code = "R1", ref_name = "r1",
                                       select_final = c("1", "x"),
                                       match_code = c(2, NA)))
  expect_identical(rev$query_code, c("A", "B"))
  expect_true(all(.fm_reviewer_cols %in% names(rev)))
  expect_identical(rev$select_final, c(1L, NA))
  expect_identical(rev$match_code, c(2L, NA))
})

test_that("import errors of the selected rows of one item", {
  expect_identical(.fm_import_errors(sel_rows(1), TRUE), character(0))
  expect_identical(.fm_import_errors(sel_rows(NA), TRUE),
                   "missing or invalid match_code")
  expect_identical(.fm_import_errors(sel_rows(c(1, 1)), TRUE), character(0))
  expect_identical(.fm_import_errors(sel_rows(c(1, 1)), FALSE),
                   "several rows selected without match_code 5")
  expect_identical(.fm_import_errors(sel_rows(c(5, 5)), FALSE), character(0))
  expect_identical(.fm_import_errors(sel_rows(4, "manual_entry"), TRUE),
                   c("manual row selected without manual_ref_code",
                     "code 3/4 without comment or assumption_note",
                     "code 3/4 without final_note"))
  expect_identical(.fm_import_errors(sel_rows(9, "manual_entry"), TRUE),
                   character(0))
  expect_identical(.fm_import_errors(sel_rows(3, comment = "why",
                                              final_note = "ok"), TRUE),
                   character(0))
})

test_that("selected rows: report per item and importable rows", {
  rev <- data.frame(query_code = c("A", "A", "B", "C"),
                    row_type = "candidate", select_final = c(1L, 0L, 1L, NA),
                    match_code = c(1L, NA, NA, NA), manual_ref_code = NA,
                    comment = NA, assumption_note = NA, final_note = NA,
                    stringsAsFactors = FALSE)
  s <- .fm_import_selected(rev, TRUE)
  expect_identical(s$report$status, c("imported", "error", "open"))
  expect_identical(s$report$reason,
                   c("", "missing or invalid match_code", "no selection"))
  expect_identical(nrow(s$new), 1L)
  expect_identical(nrow(.fm_import_selected(rev[4, ], TRUE)$new), 0L)
})

test_that("final reference item: manual code, none for unmatched", {
  new <- data.frame(row_type = c("candidate", "manual_entry", "manual_entry"),
                    ref_code = c("R1", NA, NA), ref_name = c("r1", NA, NA),
                    manual_ref_code = c(NA, "R9", NA),
                    manual_ref_name = c(NA, "r9", NA),
                    match_code = c(1L, 4L, 9L), stringsAsFactors = FALSE)
  out <- .fm_import_final_ref(new)
  expect_identical(out$ref_code, c("R1", "R9", NA))
  expect_identical(out$ref_name, c("r1", "r9", NA))
  expect_identical(.fm_import_final_ref(new[0, ]), new[0, ])
})

test_that("decision-log rows carry the labels, version and file name", {
  new <- .fm_import_prepare(data.frame(
    review_id = "A|r1", query_name = "a", row_type = "candidate",
    ref_code = "R1", ref_name = "r1", select_final = 1, match_code = 2,
    round = 1))
  lg <- .fm_import_log_rows(new, "v1", "dir/review.xlsx")
  expect_identical(lg$match_label,
                   fm_match_codes()$label[fm_match_codes()$code == 2])
  expect_identical(lg$reference_version, "v1")
  expect_identical(lg$source_file, "review.xlsx")
  expect_identical(lg$round, "1")
  expect_true(is.na(lg$form_gap))
})

test_that("consolidation status and final decisions", {
  all_q <- data.frame(query_code = c("A", "B", "B", "C"),
                      query_name = c("a", "b", "b", "c"))
  dec <- data.frame(query_code = c("B", "A", "A"),
                    query_name = c("b", "a", "a"),
                    ref_code = c("R2", "R3", "R1"), ref_name = NA,
                    match_code = c(1L, 5L, 5L), match_label = NA,
                    status = "decided", stringsAsFactors = FALSE)
  st <- .fm_consolidate_status(all_q, dec, NULL, "whole_item")
  expect_identical(st$group, c("A", "B", "C"))
  expect_identical(st$answered, c(TRUE, TRUE, FALSE))
  out <- .fm_consolidate_decisions(dec, NULL)
  expect_identical(out$ref_code, c("R1", "R3", "R2"))
  expect_identical(out$n_ref_items, c(2L, 2L, 1L))
  expect_false("status" %in% names(out))
  expect_identical(names(out)[1:3], c("query_code", "group", "level"))
})
