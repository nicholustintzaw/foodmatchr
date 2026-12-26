# Unit tests for the internal steps of fm_review_export() (review_export.R)
# and of the metadata sheet (review_metadata.R).

ex <- function(f) {
  read.csv(system.file("extdata", "examples", f, package = "foodmatchr"),
           colClasses = "character")
}
q <- fm_facets(ex("example_diet.csv"), code = "code", name = "name_en",
               source = "diet")
r <- fm_facets(ex("example_reference.csv"), code = "code",
               name = "name_en", source = "reference")
m <- fm_match(q, r, identity_min = 0.3, k = 3)

test_that("review rows have one manual_entry row per query item", {
  rows <- .fm_review_rows(m, "has_candidate")
  items <- unique(c(m$candidates$query_code, m$no_identity_match$code))
  man <- rows[rows$row_type == "manual_entry", ]
  expect_setequal(man$query_code, items)
  expect_false(anyDuplicated(man$query_code) > 0)
  expect_true(all(man$rank == 99L))
  no_cand <- m$no_identity_match$code
  expect_true(all(rows$has_candidate[rows$query_code %in% no_cand] == "no"))
  expect_true(all(rows$has_candidate[!rows$query_code %in% no_cand] == "yes"))
})

test_that("decided items are dropped unless include_decided", {
  rows <- data.frame(query_code = c("A", "A", "B"), rank = c(1, 99, 99))
  log <- data.frame(query_code = "A", imported_at = "2026-12-25 10:00",
                    round = "1", match_code = "1")
  expect_identical(.fm_drop_decided(rows, NULL, FALSE), rows)
  expect_identical(.fm_drop_decided(rows, log, TRUE), rows)
  expect_identical(.fm_drop_decided(rows, log, FALSE)$query_code, "B")
})

test_that("extra information is added with a prefix, without the names", {
  rows <- data.frame(query_code = c("A", "B", "C"))
  info <- data.frame(code = c("B", "A"), name = c("b", "a"),
                     group = c("g2", "g1"))
  out <- .fm_add_info(rows, info, "query_code", "query_")
  expect_named(out, c("query_code", "query_group"))
  expect_identical(out$query_group, c("g1", "g2", NA))
  expect_error(.fm_add_info(rows, data.frame(id = 1), "query_code", "query_"))
})

test_that("drop keeps the always-kept columns, with a warning", {
  rows <- data.frame(review_id = "A|r1", channel = "x", total = 1,
                     select_final = NA)
  expect_identical(.fm_drop_cols(rows, NULL, "has_candidate"), rows)
  expect_named(.fm_drop_cols(rows, c("channel", "tot.*"), "has_candidate"),
               c("review_id", "select_final"))
  expect_warning({
    out <- .fm_drop_cols(rows, "review_id|channel", "has_candidate")
  }, "always-kept columns not dropped: review_id")
  expect_named(out, c("review_id", "total", "select_final"))
})

test_that("arranged rows: sorted, keys first, reviewer columns empty", {
  rows <- .fm_review_rows(m, "has_candidate")
  out <- .fm_arrange_review(rows, 2, "has_candidate", NULL,
                            c("query_name", "review_id"))
  expect_identical(names(out)[1:2], c("query_name", "review_id"))
  expect_true(all(out$round == "2"))
  expect_false(is.unsorted(out$query_code))
  expect_true(all(setdiff(.fm_reviewer_cols, "apply_to_repeats") %in%
                    names(out)))
  expect_false(any(c("name_group", "apply_to_repeats") %in% names(out)))
  expect_true(all(is.na(out$select_final)))
  expect_identical(out$review_id[out$row_type == "manual_entry"][1],
                   paste0(out$query_code[1], "|manual"))
  expect_identical(.fm_item_of_row(out), out$query_code)
  expect_identical(rownames(out), as.character(seq_len(nrow(out))))
})

test_that("instruction lines name the lists and the reference-list sheet", {
  without <- .fm_instruction_lines("diet", "fe", "has_candidate")
  with <- .fm_instruction_lines("diet", "fe", "has_candidate", "fe_list")
  expect_length(without, 14)
  expect_match(without[1], "Query list = diet", fixed = TRUE)
  expect_match(without[4], "^has_candidate = no")
  expect_false(any(grepl("fe_list", without, fixed = TRUE)))
  expect_match(with[8], "(pick it from the fe_list sheet)", fixed = TRUE)
})

test_that("settings table lists the matching and export settings", {
  rows <- data.frame(review_id = "A|r1", select_final = NA)
  st <- .fm_settings_table(
    list(k = 3, weights = c(a = 1, b = 2), none = NULL), rows, 1, "diet",
    "fe", "", "has_candidate")
  v <- stats::setNames(st$value, st$setting)
  expect_identical(unname(v[c("k", "weights", "none")]),
                   c("3", "a=1, b=2", "NULL"))
  expect_identical(unname(v["review_columns"]), "review_id,select_final")
  expect_identical(unname(v["reference_list_sheet"]), "")
  expect_identical(unname(v["foodmatchr_version"]),
                   as.character(utils::packageVersion("foodmatchr")))
})

test_that("column meanings come from the schema, the notes or the name", {
  mean_of <- function(nm, notes = NULL, has_rl = TRUE) {
    .fm_review_col_meaning(nm, "flag", "diet", "fe", "fe_list", has_rl, notes)
  }
  # the candidate flag takes the meaning of has_candidate
  expect_identical(mean_of("flag"),
                   .fm_schema_meaning("has_candidate", "has_candidate", "diet",
                                      "fe", "fe_list", TRUE))
  expect_identical(mean_of("has_candidate")[3],
                   "Column added by the workflow script.")
  expect_match(mean_of("manual_ref_code")[3], "fe_list sheet; drop-down",
               fixed = TRUE)
  expect_false(grepl("drop-down", mean_of("manual_ref_code", has_rl = FALSE)[3],
                     fixed = TRUE))
  expect_identical(mean_of("select_final", c(select_final = "Note"))[3],
                   "Note")
  expect_identical(mean_of("extra", c(extra = "Note")),
                   c("information", "package", "Note"))
  expect_match(mean_of("state_cooking")[3], "Comparison of the cooking method")
  expect_match(mean_of("state_new")[3], "Comparison of the new:")
  expect_match(mean_of("q_fat")[3], "query name read as fat level")
  expect_match(mean_of("r_part")[3], "reference name read as part of")
  expect_match(mean_of("query_group")[3], "query item (diet): group",
               fixed = TRUE)
  expect_match(mean_of("ref_group")[3], "reference item (fe): group",
               fixed = TRUE)
  expect_identical(mean_of("my_col")[3], "Column added by the workflow script.")
})

test_that("reference-list column meanings", {
  f <- function(nm, notes = NULL) {
    .fm_ref_col_meaning(nm, "code", notes)
  }
  expect_match(f("code"), "manual_ref_code")
  expect_match(f("name_en"), "(English)", fixed = TRUE)
  expect_match(f("name_local"), "local language")
  expect_identical(f("group"), "Reference list column.")
  expect_identical(f("group", c(group = "Food group")), "Food group")
})

test_that("metadata sheet list follows the workbook sheets", {
  s <- .fm_meta_sheets("fe", "fe_list", TRUE, TRUE)
  expect_identical(s$sheet, c("metadata", "instructions", "review",
                              "match_codes", "fe_list", "settings"))
  expect_false(anyNA(s$content))
  s2 <- .fm_meta_sheets("fe", "fe_list", FALSE, FALSE)
  expect_identical(s2$sheet, c("metadata", "instructions", "review",
                               "settings"))
})

test_that("export arguments are checked before anything is written", {
  f <- tempfile(fileext = ".xlsx")
  expect_error(.fm_check_export_args(m, f, FALSE, c(query = "a"), "ref"),
               "`list_labels` must be")
  expect_error(.fm_check_export_args(m, f, FALSE,
                                     c(query = "a", ref = "b"), "review"),
               "`ref_list_sheet` must be")
  expect_error(.fm_check_export_args(m, f, FALSE,
                                     c(query = "a", ref = "b"), "bad/name"),
               "`ref_list_sheet` must be")
  expect_error(.fm_check_export_args(list(), f, FALSE,
                                     c(query = "a", ref = "b"), "ref"))
  expect_true(.fm_check_export_args(m, f, FALSE, c(query = "a", ref = "b"),
                                    "ref"))
})
