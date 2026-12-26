# Unit tests for the internal steps of fm_review_qc() (review_qc_checks.R).

# a small review sheet as read from the workbook
sheet <- function() {
  data.frame(
    review_id = c("A|r1", "A|manual", "B|r1", "B|manual", "C|manual"),
    row_type = c("candidate", "manual_entry", "candidate", "manual_entry",
                 "manual_entry"),
    query_name = c("a", "a", "b", "b", "c"),
    ref_code = c("R1", NA, "R2", NA, NA),
    ref_name = c("r1", NA, "r2", NA, NA),
    select_final = c(1, NA, 1, 1, NA),
    match_code = c(3, NA, 1, 9, 2),
    manual_ref_code = c(NA, "R9", NA, " ", NA),
    comment = c(NA, NA, "", NA, NA),
    final_note = c("ok", NA, NA, NA, NA),
    expert_question = c(NA, NA, NA, NA, "why?"),
    stringsAsFactors = FALSE)
}

test_that("blank and filled cells", {
  expect_identical(.fm_blank(c(NA, "", "  ", "x")), c(TRUE, TRUE, TRUE, FALSE))
  d <- data.frame(a = c("x", NA), b = c(NA, " "))
  expect_identical(.fm_any_filled(d, c("a", "b", "zz")), c(TRUE, FALSE))
  expect_false(.fm_any_filled(d, "zz"))
})

test_that("prepare: query_code, absent columns, text and row numbers", {
  rev <- .fm_qc_prepare(sheet())
  expect_identical(rev$query_code, c("A", "A", "B", "B", "C"))
  cols <- c(setdiff(.fm_reviewer_cols, "apply_to_repeats"), "round")
  expect_true(all(cols %in% names(rev)))
  expect_false("apply_to_repeats" %in% names(rev))   # no name groups
  expect_type(rev$select_final, "character")
  expect_type(rev$match_code, "character")
  expect_true(is.na(rev$manual_ref_code[4]))
  expect_true(is.na(rev$comment[3]))
  expect_identical(rev$row_no, 2:6)
})

test_that("flags and annotation", {
  rev <- .fm_qc_prepare(sheet())
  fl <- .fm_qc_flags(rev, c("comment", "assumption_note"), "final_note", 9)
  expect_identical(fl$is_sel, c(TRUE, FALSE, TRUE, TRUE, FALSE))
  expect_identical(fl$is_man, c(FALSE, TRUE, FALSE, TRUE, TRUE))
  expect_identical(fl$has_final, c(TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(fl$asked, c(FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_identical(fl$um, c(FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(.fm_qc_flags(rev, "comment", character(0), 9)$has_final,
                   rep(TRUE, 5))
  rev <- .fm_qc_annotate(rev, fl, NULL)
  expect_identical(rev$group, rev$query_code)
  expect_identical(rev$final_ref_code, c("R1", "R9", "R2", NA, NA))
  expect_identical(rev$match_label[1],
                   fm_match_codes()$label[fm_match_codes()$code == 3])
})

test_that("masks flag the expected rows", {
  rev <- .fm_qc_prepare(sheet())
  fl <- .fm_qc_flags(rev, c("comment", "assumption_note"), "final_note", 9)
  rev <- .fm_qc_annotate(rev, fl, NULL)
  qs <- .fm_qc_query_status(rev, fl$is_sel)
  expect_identical(qs$n_selected, c(1L, 2L, 0L))
  st <- .fm_group_status(qs, "whole_item")
  k <- .fm_qc_masks(rev, fl, st, c("R1", "R2"), c(3, 4), 9)
  expect_identical(which(k$note), 1L)                 # code 3, no reason
  expect_identical(which(k$munsel), 2L)               # manual code, unselected
  expect_identical(which(k$codens), 5L)               # code, not selected
  expect_identical(which(k$expert), 5L)
  expect_identical(which(k$onote), 4L)                # code 9, no rationale
  expect_false(any(k$munk))                           # R9 not selected
  expect_false(any(.fm_qc_masks(rev, fl, st, NULL, 3, 9)$munk))
  nd <- .fm_qc_no_decision(qs, st)
  expect_identical(nd$query_code, "C")
  d <- .fm_qc_tables(rev, fl, qs, st, k, "my_col")
  expect_identical(d$rn$missing, "reason")
  expect_identical(names(d$rn)[1:3], c("row_no", "review_id", "missing"))
  expect_identical(d$mu$query_code, c("B", "B"))
  expect_identical(d$mu$n_selected, c(2L, 2L))
  expect_identical(nrow(d$selected), 3L)
  expect_identical(d$smry$n[d$smry$item == "selected rows"], 3L)
})

test_that("reference codes: given, from the sheet, or none", {
  expect_identical(.fm_qc_ref_codes("no_file.xlsx", "R1", NULL), "R1")
  skip_if_not_installed("openxlsx")
  f <- tempfile(fileext = ".xlsx")
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "review")
  openxlsx::addWorksheet(wb, "fe")
  openxlsx::writeData(wb, "fe", data.frame(code = c("R1", "R2")))
  openxlsx::saveWorkbook(wb, f)
  expect_null(.fm_qc_ref_codes(f, NULL, NULL))         # no settings sheet
  expect_identical(.fm_qc_ref_codes(f, NULL, "fe"), c("R1", "R2"))
})

test_that("added columns are counted and stop rows summed", {
  xc <- .fm_qc_extra_cols(data.frame(x = c("a", " ", NA), y = 1:3),
                          c("x", "y"))
  expect_identical(xc$n_filled, c(1, 3))
  checks <- list(list(level = "stop", data = data.frame(a = 1:2)),
                 list(level = "info", data = data.frame(a = 1:5)),
                 list(level = "stop", data = data.frame(a = 1)))
  expect_identical(.fm_qc_n_stop(checks), 3)
})
