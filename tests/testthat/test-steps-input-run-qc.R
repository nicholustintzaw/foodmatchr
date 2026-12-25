# Unit tests for the internal steps of fm_check_input() (input.R),
# fm_run_match() (run.R), fm_write_qc() and fm_registry_ids() (qc.R).

test_that("input: one check's rows, or NULL", {
  expect_null(.fm_input_issue(c("A", "B"), integer(0), "x", "d"))
  out <- .fm_input_issue(c(1, 2), 2L, "x", "d")
  expect_identical(out$code, "2")
  expect_identical(out$row, 2L)
})

test_that("input: script flags on the English name", {
  sc <- .fm_script_flags(c("Rice", "Ph\u1edf b\u00f2", "Bread / \u1781",
                           NA, "\u1781"))
  expect_identical(sc$non_latin, c(FALSE, FALSE, TRUE, FALSE, TRUE))
  expect_identical(sc$accented, c(FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_identical(sc$bilingual, c(FALSE, FALSE, TRUE, FALSE, FALSE))
})

test_that("input: empty result and printed report", {
  e <- .fm_input_bind(list())
  expect_identical(nrow(e), 0L)
  expect_named(e, c("row", "code", "check", "detail"))
  expect_output(.fm_input_report(e, 3), "3 rows checked.*no issues found")
  out <- .fm_input_bind(list(.fm_input_issue("A", 1L, "missing_name", "d")))
  expect_output(.fm_input_report(out, 1), "missing_name +1 row\\(s\\)")
})

test_that("run: trace columns and candidate table", {
  tr <- data.frame(code = c("B", "A"), src = c("sb", "sa"))
  expect_null(.fm_trace_cols(NULL, "A"))
  expect_identical(.fm_trace_cols(tr, c("A", "C"))$src, c("sa", NA))
  expect_error(.fm_trace_cols(data.frame(id = 1), "A"))
  ca <- data.frame(query_code = "A", query_name = "a", ref_code = "R",
                   ref_name = "r", rank = 1L)
  expect_named(.fm_run_candidates(ca, tr, NULL),
               c("query_code", "query_name", "src", "ref_code", "ref_name",
                 "rank"))
  expect_identical(.fm_run_candidates(ca, NULL, NULL), ca)
})

test_that("run: workbook labels from `labels` unless given", {
  expect_identical(.fm_run_review_args(list(), c("query", "ref")), list())
  expect_identical(.fm_run_review_args(list(), c("diet", "fe"))$list_labels,
                   c(query = "query list (diet)",
                     ref = "reference list (fe)"))
  given <- list(list_labels = c(query = "a", ref = "b"))
  expect_identical(.fm_run_review_args(given, c("diet", "fe")), given)
})

test_that("qc: summary table with default level and action", {
  k1 <- fm_qc_check("one", "d1", data.frame(a = 1:2))
  k2 <- fm_qc_check("two", "d2", data.frame(), level = "stop",
                    action = "fix")
  k1$level <- NULL; k1$action <- NULL
  s <- .fm_qc_index(list(k1, k2), c("one", "two"))
  expect_identical(s$level, c("review", "stop"))
  expect_identical(s$action, c("", "fix"))
  expect_identical(s$n_rows, c(2, 0))
  expect_identical(s$sheet, c("one", "two"))
})

test_that("registry: read, check and number new keys", {
  f <- tempfile(fileext = ".csv")
  cols <- c("id", "key", "date_first_seen")
  reg <- .fm_registry_read(f, cols, "VN")
  expect_identical(nrow(reg), 0L)
  expect_named(reg, cols)
  add <- .fm_registry_new(reg, data.frame(k = c("a", "b")), c("a", "b"),
                          c(TRUE, TRUE), NULL, "VN", 3, "2026-12-25")
  expect_identical(add$id, c("VN001", "VN002"))
  more <- .fm_registry_new(add, data.frame(k = "c", g = "x"), "c", TRUE,
                           "g", "VN", 2, "2026-12-25")
  expect_identical(more$id, "VN03")
  expect_identical(more$g, "x")
  fm_write_csv(add, f)
  expect_identical(.fm_registry_read(f, cols, "VN")$id, c("VN001", "VN002"))
  expect_error(.fm_registry_read(f, cols, "XX"), "without the prefix")
  expect_error(.fm_registry_read(f, c(cols, "g"), "VN"),
               "Registry columns must be")
})
