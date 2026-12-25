skip_if_not_installed("openxlsx")

ex <- function(f) {
  read.csv(system.file("extdata", "examples", f, package = "foodmatchr"),
           colClasses = "character")
}
q <- fm_facets(ex("example_diet.csv"), code = "code", name = "name_en",
               source = "diet")
r <- fm_facets(ex("example_reference.csv"), code = "code",
               name = "name_en", source = "reference")
m <- fm_match(q, r, identity_min = 0.3, k = 3)

# a reviewed workbook: every query answered with the manual row, code 9 and a
# comment, then the cases under test
reviewed <- function() {
  f <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f,
                                    ref_list = data.frame(code = r$code,
                                                          name = r$name),
                                    ref_list_sheet = "ref_items"))
  x <- openxlsx::read.xlsx(f, "review")
  x$select_final <- NA; x$match_code <- NA; x$comment <- NA
  man <- x$row_type == "manual_entry"
  x$select_final[man] <- 1; x$match_code[man] <- 9
  x$comment[man] <- "not in reference"
  list(f = f, x = x)
}
save_rev <- function(f, x) {
  wb <- openxlsx::loadWorkbook(f); openxlsx::writeData(wb, "review", x)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
}
row_of <- function(x, qc, type = "manual_entry", k = 1) {
  which(x$query_code == qc & x$row_type == type)[k]
}

test_that("fm_review_qc finds the reviewer problems", {
  w <- reviewed(); x <- w$x
  cand <- table(x$query_code[x$row_type == "candidate"])
  two <- setdiff(names(cand)[cand >= 2],
                 c("D001", "D002", "D003", "D004", "D007", "D008", "D009"))
  qm <- two[1]; q3 <- two[2]
  # whole item G1 = D001, parts D002 + D003: whole answered, parts open
  grp <- data.frame(code = x$query_code[!duplicated(x$query_code)])
  grp$group <- ifelse(grp$code %in% c("D001", "D002", "D003"), "G1", grp$code)
  grp$level <- "single_item"
  grp$level[grp$group == "G1"] <- "ingredient"
  grp$level[grp$code == "D001"] <- "whole_item"
  # parts open: whole answers G1
  for (p in c("D002", "D003")) {
    i <- row_of(x, p); x$select_final[i] <- NA; x$match_code[i] <- NA
  }
  # no decision
  i <- row_of(x, "D004"); x$select_final[i] <- NA; x$match_code[i] <- NA
  # two candidates selected
  i <- row_of(x, qm); x$select_final[i] <- NA; x$match_code[i] <- NA
  for (k in 1:2) {
    i <- row_of(x, qm, "candidate", k)
    x$select_final[i] <- 1; x$match_code[i] <- 1
  }
  i <- row_of(x, q3); x$select_final[i] <- NA; x$match_code[i] <- NA
  x$comment[i] <- NA
  # assumption, no note
  i <- row_of(x, q3, "candidate"); x$select_final[i] <- 1; x$match_code[i] <- 3
  # unknown code
  i <- row_of(x, "D009"); x$match_code[i] <- 4; x$manual_ref_code[i] <- "R999"
  x$final_note[i] <- "proxy agreed"
  # manual without code
  i <- row_of(x, "D008"); x$match_code[i] <- 1; x$comment[i] <- NA
  # 9 without note: info
  i <- row_of(x, "D007"); x$comment[i] <- NA
  save_rev(w$f, x)

  res <- fm_review_qc(w$f, groups = grp, ref_list_sheet = "ref_items")
  ck <- setNames(res$checks, vapply(res$checks, `[[`, character(1), "name"))
  expect_true(all(vapply(res$checks, inherits, logical(1), "fm_qc_check")))
  expect_identical(ck$review_no_decision$data$query_code, "D004")
  expect_false("D003" %in% ck$review_no_decision$data$query_code)
  expect_identical(unique(ck$review_multi_selected$data$query_code), qm)
  expect_identical(nrow(ck$review_multi_selected$data), 2L)
  expect_identical(ck$review_rationale_missing$data$query_code, q3)
  expect_identical(ck$review_rationale_missing$data$missing,
                   "reason and final note")
  expect_identical(ck$review_manual_ref_unknown$data$query_code, "D009")
  expect_identical(ck$review_manual_no_ref$data$query_code, "D008")
  expect_true("D007" %in% ck$review_unmatched_no_rationale$data$query_code)
  expect_identical(nrow(ck$review_whole_and_parts$data), 0L)
  expect_identical(res$status$status[res$status$group == "G1"], "answered")
  expect_identical(res$n_stop, 4)
  sel <- res$selected
  expect_true(all(is.na(sel$final_ref_code[sel$match_code == "9"])))
  expect_identical(sel$final_ref_code[sel$query_code == "D009"], "R999")

  # whole item and a part both answered
  i <- row_of(x, "D003"); x$select_final[i] <- 1; x$match_code[i] <- 9
  save_rev(w$f, x)
  res2 <- fm_review_qc(w$f, groups = grp)
  ck2 <- setNames(res2$checks, vapply(res2$checks, `[[`, character(1), "name"))
  expect_setequal(ck2$review_whole_and_parts$data$query_code,
                  c("D001", "D003"))
  # sheet found via settings
  expect_identical(ck2$review_manual_ref_unknown$data$query_code, "D009")
  # explicit codes win
  res3 <- fm_review_qc(w$f, groups = grp, ref_codes = c(r$code, "R999"))
  ck3 <- setNames(res3$checks, vapply(res3$checks, `[[`, "", "name"))
  expect_identical(nrow(ck3$review_manual_ref_unknown$data), 0L)

  qcf <- tempfile(fileext = ".xlsx")
  fm_write_qc(res$checks, qcf)
  expect_true("review_multi_selected" %in% openxlsx::getSheetNames(qcf))
})

test_that("fm_review_import: allow_multi and unmatched candidate rows", {
  w <- reviewed(); x <- w$x
  cand <- table(x$query_code[x$row_type == "candidate"])
  qm <- names(cand)[cand >= 2][1]
  i <- row_of(x, qm); x$select_final[i] <- NA; x$match_code[i] <- NA
  for (k in 1:2) {
    i <- row_of(x, qm, "candidate", k)
    x$select_final[i] <- 1; x$match_code[i] <- 1
  }
  qc9 <- setdiff(names(cand), qm)[1]
  i <- row_of(x, qc9); x$select_final[i] <- NA
  i <- row_of(x, qc9, "candidate"); x$select_final[i] <- 1; x$match_code[i] <- 9
  save_rev(w$f, x)
  # review stage (default): several selected rows are imported
  b <- suppressMessages(fm_review_import(w$f))
  expect_identical(b$report$status[b$report$query_code == qm], "imported")
  # strict rule: several rows need match_code 5
  a <- suppressMessages(fm_review_import(w$f, allow_multi = FALSE))
  expect_identical(a$report$status[a$report$query_code == qm], "error")
  expect_identical(sum(b$log$query_code == qm), 2L)
  expect_true(is.na(b$log$ref_code[b$log$query_code == qc9]))
})

test_that(paste0("fm_review_consolidate combines rounds, keeps multiple ",
                 "picks and stops when open"), {
  w <- reviewed(); x <- w$x
  cand <- table(x$query_code[x$row_type == "candidate"])
  qm <- setdiff(names(cand)[cand >= 2], "D004")[1]
  i <- row_of(x, qm); x$select_final[i] <- NA; x$match_code[i] <- NA
  for (k in 1:2) {
    i <- row_of(x, qm, "candidate", k)
    x$select_final[i] <- 1; x$match_code[i] <- 1
  }
  # left open in round 1
  i <- row_of(x, "D004"); x$select_final[i] <- NA; x$match_code[i] <- NA
  save_rev(w$f, x)

  expect_error(suppressMessages(fm_review_consolidate(w$f, allow_multi = TRUE)),
               "unanswered")
  # round 2: only the open query comes back
  log1 <- suppressMessages(fm_review_import(w$f, allow_multi = TRUE))$log
  f2 <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f2, decision_log = log1, round = 2))
  y <- openxlsx::read.xlsx(f2, "review")
  expect_identical(unique(y$query_code), "D004")
  i <- which(y$row_type == "manual_entry")
  y$select_final[i] <- 1; y$match_code[i] <- 9
  save_rev(f2, y)

  logf <- tempfile(fileext = ".csv")
  fin <- suppressMessages(fm_review_consolidate(c(w$f, f2), log_file = logf,
                                                allow_multi = TRUE))
  d <- fin$decisions
  expect_true(file.exists(logf))
  expect_setequal(unique(d$query_code), unique(x$query_code))
  expect_identical(d$n_ref_items[d$query_code == qm], c(2L, 2L))
  expect_true(is.na(d$ref_code[d$query_code == "D004"]))
  expect_identical(d$round[d$query_code == "D004"], "2")
  expect_true(all(fin$status$answered))
  # consolidation (default): several rows with code 1 stop it ...
  expect_error(suppressMessages(fm_review_consolidate(c(w$f, f2))),
               "several rows selected without match_code 5")
  # ... and pass when the reviewer codes them 5 (multiple match)
  x5 <- x
  x5$match_code[x5$query_code == qm &
                  !is.na(x5$select_final) & x5$select_final == 1] <- 5
  save_rev(w$f, x5)
  fin5 <- suppressMessages(fm_review_consolidate(c(w$f, f2)))
  expect_identical(fin5$decisions$n_ref_items[fin5$decisions$query_code == qm],
                   c(2L, 2L))

  # a stop-level row (code 3 without rationale) blocks consolidation
  i <- row_of(y, "D004"); y$match_code[i] <- 3
  save_rev(f2, y)
  expect_error(suppressMessages(fm_review_consolidate(c(w$f, f2))),
               "review_rationale_missing")
})

test_that(paste0("final note: codes 3/4 need reason and final note; ",
                 "expert rows; extra columns"), {
  w <- reviewed(); x <- w$x
  rv <- names(x)
  rc <- c("select_final", "match_code", "manual_ref_code", "manual_ref_name",
          "form_gap_note", "assumption_note", "comment", "reviewer",
          "review_date", "expert_question", "expert_response", "final_note",
          "final_reviewer", "final_date")
  # exported in this order
  expect_identical(rv[rv %in% rc], rc)
  # reason (comment), no final note
  i <- row_of(x, "D001"); x$match_code[i] <- 3; x$manual_ref_code[i] <- "R001"
  i <- row_of(x, "D002"); x$match_code[i] <- 4; x$manual_ref_code[i] <- "R001"
  x$final_note[i] <- "ok after expert"
  # expert, no final note
  i <- row_of(x, "D005"); x$expert_question[i] <- "Is this sold here?"
  # closed
  i <- row_of(x, "D006"); x$expert_response[i] <- "yes"
  x$final_note[i] <- "kept"
  # added by hand
  x$my_note <- NA; x$my_note[1] <- "own column"
  save_rev(w$f, x)
  res <- fm_review_qc(w$f)
  ck <- setNames(res$checks, vapply(res$checks, `[[`, "", "name"))
  expect_identical(ck$review_rationale_missing$data$query_code, "D001")
  expect_identical(ck$review_rationale_missing$data$missing, "final note")
  expect_identical(ck$review_expert_no_final_note$data$query_code, "D005")
  expect_identical(ck$review_extra_columns$data$column, "my_note")
  expect_identical(ck$review_extra_columns$data$n_filled, 1)
  res_nf <- fm_review_qc(w$f, final_note_cols = NULL)
  i_rm <- which(names(ck) == "review_rationale_missing")
  expect_identical(nrow(res_nf$checks[[i_rm]]$data), 0L)
  # import: same rule; final columns go into the log, the extra column does not
  imp <- suppressMessages(fm_review_import(w$f))
  expect_identical(imp$report$reason[imp$report$query_code == "D001"],
                   "code 3/4 without final_note")
  expect_identical(imp$log$final_note[imp$log$query_code == "D002"],
                   "ok after expert")
  expect_true(all(c("final_note", "final_reviewer", "final_date") %in%
                    names(imp$log)))
  expect_false("my_note" %in% names(imp$log))
})

test_that("QC, import and consolidation results have a class and print", {
  w <- reviewed(); save_rev(w$f, w$x)
  qc <- fm_review_qc(w$f)
  expect_s3_class(qc, "fm_review_qc")
  expect_output(print(qc), "stop-level rows   : 0")
  imp <- suppressMessages(fm_review_import(w$f))
  expect_s3_class(imp, "fm_review_import")
  expect_output(print(imp), "with errors       : 0")
  fin <- suppressMessages(fm_review_consolidate(w$f))
  expect_s3_class(fin, "fm_review_consolidate")
  expect_output(print(fin), "groups answered")
  # the contents are unchanged: plain list access still works
  expect_named(fin, c("decisions", "log", "status", "report"))
  expect_s3_class(fin$decisions, "data.frame")
})

# rewrite one sheet of a workbook with a data frame
rewrite_sheet <- function(f, sheet, d) {
  wb <- openxlsx::loadWorkbook(f)
  openxlsx::removeWorksheet(wb, sheet); openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, d)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
}

test_that("an older workbook without reviewer columns is read, with a note", {
  w <- reviewed()
  # as written before the final-note columns existed (0.0.0.9005)
  old <- w$x[, setdiff(names(w$x),
                       c("final_note", "final_reviewer", "final_date"))]
  rewrite_sheet(w$f, "review", old)
  st <- openxlsx::read.xlsx(w$f, "settings")
  rewrite_sheet(w$f, "settings", st[st$setting != "review_columns", ])
  msg <- capture_messages({
    qc <- fm_review_qc(w$f)
  })
  expect_true(any(grepl(
    "treated as empty: final_note, final_reviewer, final_date", msg,
    fixed = TRUE)))
  expect_identical(qc$n_stop, 0)
  msg <- capture_messages({
    imp <- fm_review_import(w$f)
  })
  expect_true(any(grepl("final_note", msg, fixed = TRUE)))
  expect_true(all(imp$report$status == "imported"))
})

test_that("columns dropped at export are not reported as missing", {
  f <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f,
                                    drop = "expert_question|expert_response"))
  x <- openxlsx::read.xlsx(f, "review")
  expect_false("expert_question" %in% names(x))
  msg <- capture_messages(fm_review_qc(f))
  expect_false(any(grepl("treated as empty", msg, fixed = TRUE)))
})

test_that("a workbook from a newer foodmatchr gives a message", {
  w <- reviewed(); save_rev(w$f, w$x)
  st <- openxlsx::read.xlsx(w$f, "settings")
  st$value[st$setting == "foodmatchr_version"] <- "99.0.0"
  rewrite_sheet(w$f, "settings", st)
  msg <- capture_messages(fm_review_qc(w$f))
  expect_true(any(grepl("newer than the installed", msg, fixed = TRUE)))
})

test_that("a sheet that is not a review sheet stops with a clear message", {
  f <- tempfile(fileext = ".xlsx")
  openxlsx::write.xlsx(list(review = data.frame(a = 1, b = "x")), f)
  expect_error(fm_review_import(f),
               "Not a foodmatchr review sheet; missing: review_id")
  expect_error(fm_review_qc(f),
               "Not a foodmatchr review sheet; missing: review_id")
})

test_that("review dates are optional and kept in any form", {
  w <- reviewed(); x <- w$x
  sel <- which(!is.na(x$select_final) & x$select_final == 1)
  # empty, free text, day/month, and a number as Excel may store a date
  x$review_date[sel] <- rep_len(c(NA, "last week", "25/12", "46016"),
                                length(sel))
  x$final_date[sel] <- NA
  save_rev(w$f, x)
  qc <- fm_review_qc(w$f)
  expect_identical(qc$n_stop, 0)
  fin <- suppressMessages(fm_review_consolidate(w$f))
  expect_setequal(fin$log$review_date,
                  unique(rep_len(c(NA, "last week", "25/12", "46016"),
                                 length(sel))))
  # the metadata sheet says the dates are optional
  md <- openxlsx::read.xlsx(w$f, "metadata", colNames = FALSE)
  expect_true(any(grepl("Optional: date of the decision, in any form",
                        md[[2]], fixed = TRUE)))
})
