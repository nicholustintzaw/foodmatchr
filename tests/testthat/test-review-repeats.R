skip_if_not_installed("openxlsx")

# Name groups (fm_review_export(group_repeats = TRUE)): export, import, QC
# and consolidation. D011, D012 repeat "Cassava, flour" (D005); D013, D014
# repeat "Banana, ripe, raw" (D009).
ex <- function(f) {
  read.csv(system.file("extdata", "examples", f, package = "foodmatchr"),
           colClasses = "character")
}
diet <- rbind(ex("example_diet.csv"),
              data.frame(code = c("D011", "D012", "D013", "D014"),
                         name_en = c("Cassava flour", "cassava  flour.",
                                     "Banana, ripe, raw", "banana ripe raw"),
                         name_local = ""))
q <- fm_facets(diet, code = "code", name = "name_en", source = "diet")
r <- fm_facets(ex("example_reference.csv"), code = "code", name = "name_en",
               source = "reference")
m <- fm_match(q, r, identity_min = 0.3, k = 3)

export_groups <- function(...) {
  f <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f, group_repeats = TRUE, ...))
  f
}

# fill the review sheet in code: `edit` gets and returns the sheet
fill <- function(f, edit) {
  x <- openxlsx::read.xlsx(f, sheet = "review")
  x <- edit(x)
  wb <- openxlsx::loadWorkbook(f)
  openxlsx::writeData(wb, "review", x)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  f
}

pick <- function(x, id, code, apply = NA) {
  i <- match(id, x$review_id)
  x$select_final[i] <- 1
  x$match_code[i] <- code
  if (!is.na(apply)) x$apply_to_repeats[i] <- apply
  x
}

# every item not in `skip`: its rank-1 row with code 1, or unmatched (9)
pick_rest <- function(x, skip) {
  items <- unique(sub("[|][^|]*$", "", x$review_id))
  for (qc in setdiff(items, skip)) {
    id <- paste0(qc, "|r1")
    x <- if (id %in% x$review_id) pick(x, id, 1) else
      pick(x, paste0(qc, "|manual"), 9)
  }
  x
}

# leads D005 and D009 apply their decision; D012 has its own decision
decided <- function(x) {
  x <- pick_rest(x, c("D011", "D012", "D013", "D014"))
  x$apply_to_repeats[x$review_id %in% c("D005|r1", "D009|r1")] <- 1
  x <- pick(x, "D012|r2", 4)
  x$comment[x$review_id == "D012|r2"] <- "different product"
  x$final_note[x$review_id == "D012|r2"] <- "kept on its own"
  x
}

test_that("name groups: same cleaned name, lead = lowest code", {
  g <- .fm_name_groups(.fm_review_rows(m, "has_candidate"))
  lead <- g$name_group[match(unique(g$query_code), g$query_code)]
  names(lead) <- unique(g$query_code)
  expect_identical(unname(lead[c("D005", "D011", "D012")]),
                   rep("D005", 3))
  expect_identical(unname(lead[c("D009", "D013", "D014")]),
                   rep("D009", 3))
  expect_true(is.na(lead[["D001"]]))
})

test_that("export without group_repeats is unchanged", {
  f <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f))
  x <- openxlsx::read.xlsx(f, sheet = "review")
  expect_false(any(c("name_group", "apply_to_repeats") %in% names(x)))
  ins <- openxlsx::read.xlsx(f, sheet = "instructions")$instructions
  expect_false(any(grepl("name_group", ins, fixed = TRUE)))
})

test_that("export with group_repeats: columns, order and explanations", {
  f <- export_groups(candidate_flag = "fe_candidate")
  x <- openxlsx::read.xlsx(f, sheet = "review")
  nm <- names(x)
  expect_identical(match("name_group", nm), match("fe_candidate", nm) + 1L)
  expect_identical(match("apply_to_repeats", nm), match("match_code", nm) + 1L)
  items <- unique(x$query_code)
  expect_identical(items[match("D005", items) + 0:2],
                   c("D005", "D011", "D012"))
  expect_true(all(is.na(x$apply_to_repeats)))
  ins <- openxlsx::read.xlsx(f, sheet = "instructions")$instructions
  expect_length(grep("name_group|name group", ins), 2)
  meta <- openxlsx::read.xlsx(f, sheet = "metadata", colNames = FALSE)
  expect_true(all(c("name_group", "apply_to_repeats") %in% meta[[1]]))
})

test_that("import copies the lead's decision; an own decision is kept", {
  f <- fill(export_groups(), decided)
  res <- suppressMessages(fm_review_import(f))
  lg <- res$log
  cp <- lg[lg$source_row == "copied", ]
  expect_setequal(cp$query_code, c("D011", "D013", "D014"))
  expect_identical(cp$copied_from[cp$query_code == "D011"], "D005")
  expect_identical(cp$ref_code[cp$query_code == "D011"],
                   lg$ref_code[lg$query_code == "D005"])
  expect_identical(cp$query_name[cp$query_code == "D014"], "banana ripe raw")
  expect_identical(match("copied_from", names(lg)),
                   match("source_row", names(lg)) + 1L)
  expect_identical(lg$match_code[lg$query_code == "D012"], 4L)
  rp <- res$report
  expect_identical(rp$reason[rp$query_code == "D011"], "copied from D005")
  expect_match(rp$reason[rp$query_code == "D012"], "own decision kept")
  expect_true(all(rp$status == "imported"))
})

test_that("no copy without apply_to_repeats or with an invalid lead", {
  no_apply <- fill(export_groups(), function(x) {
    x <- decided(x)
    x$apply_to_repeats <- NA
    x
  })
  rp <- suppressMessages(fm_review_import(no_apply))$report
  expect_identical(rp$status[rp$query_code == "D011"], "open")
  bad_lead <- fill(export_groups(), function(x) {
    x <- decided(x)
    x$match_code[x$review_id == "D005|r1"] <- 3   # code 3 without notes
    x
  })
  rp <- suppressMessages(fm_review_import(bad_lead))$report
  expect_identical(rp$status[rp$query_code == "D005"], "error")
  expect_identical(rp$status[rp$query_code == "D011"], "open")
})

test_that("a multi-ingredient lead decision is copied with all its rows", {
  f <- fill(export_groups(), function(x) {
    x <- decided(x)
    x$match_code[x$review_id == "D005|r1"] <- 5
    x <- pick(x, "D005|r2", 5, apply = 1)
    x
  })
  lg <- suppressMessages(fm_review_import(f))$log
  expect_identical(nrow(lg[lg$query_code == "D011", ]), 2L)
  expect_setequal(lg$ref_code[lg$query_code == "D011"],
                  lg$ref_code[lg$query_code == "D005"])
})

test_that("old decision logs combine with logs that have copied_from", {
  plain <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, plain))
  fill(plain, function(x) pick(x, "D001|r1", 1))
  old <- suppressMessages(fm_review_import(plain))$log
  expect_false("copied_from" %in% names(old))
  f <- fill(export_groups(), decided)
  lg <- suppressMessages(fm_review_import(f, decision_log = old))$log
  expect_true(is.na(lg$copied_from[1]))
  expect_true("D011" %in% lg$query_code[lg$source_row == "copied"])
})

test_that("QC: misplaced marks, own decisions, copied items", {
  f <- fill(export_groups(), function(x) {
    x <- decided(x)
    x$apply_to_repeats[x$review_id == "D013|r1"] <- 1   # not a lead
    x$apply_to_repeats[x$review_id == "D009|r2"] <- 1   # lead, not selected
    x$apply_to_repeats[x$review_id == "D001|r1"] <- 2   # not 0 or 1
    x
  })
  qc <- fm_review_qc(f)
  ck <- stats::setNames(qc$checks,
                        vapply(qc$checks, `[[`, "", "name"))
  mis <- ck$review_repeat_apply_misplaced$data
  expect_setequal(mis$review_id, c("D013|r1", "D009|r2", "D001|r1"))
  expect_identical(mis$problem[mis$review_id == "D013|r1"],
                   "not the lead item of a name group")
  expect_identical(mis$problem[mis$review_id == "D009|r2"],
                   "row not selected (select_final is not 1)")
  expect_identical(mis$problem[mis$review_id == "D001|r1"],
                   "value other than 0 or 1")
  expect_identical(ck$review_repeat_apply_misplaced$level, "stop")
  own <- ck$review_repeat_own_decision$data
  expect_identical(own$query_code, "D012")
  expect_identical(own$same, "no")
  expect_setequal(ck$review_repeat_copied$data$query_code,
                  c("D011", "D013", "D014"))
  expect_identical(nrow(ck$review_no_decision$data), 0L)
})

test_that("QC has no name-group checks without name groups", {
  f <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f))
  nm <- vapply(fm_review_qc(f)$checks, `[[`, "", "name")
  expect_false(any(grepl("^review_repeat_", nm)))
})

test_that("consolidation keeps the copies; round 2 leaves them out", {
  f <- fill(export_groups(), decided)
  fin <- suppressMessages(fm_review_consolidate(f))
  d <- fin$decisions
  expect_identical(nrow(d), 14L)
  expect_setequal(d$query_code[d$source_row == "copied"],
                  c("D011", "D013", "D014"))
  half <- fill(export_groups(), function(x) {
    x <- pick(x, "D005|r1", 1, apply = 1)
    x
  })
  lg <- suppressMessages(fm_review_import(half))$log
  f2 <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f2, decision_log = lg, round = 2,
                                    group_repeats = TRUE))
  x2 <- openxlsx::read.xlsx(f2, sheet = "review")
  expect_false(any(c("D005", "D011", "D012") %in% x2$query_code))
  expect_true("D001" %in% x2$query_code)
  expect_identical(unique(x2$name_group[x2$query_code == "D013"]), "D009")
})

test_that("name groups work when query_code is dropped at export", {
  f <- fill(export_groups(drop = "query_code"), decided)
  x <- openxlsx::read.xlsx(f, sheet = "review")
  expect_false("query_code" %in% names(x))
  lg <- suppressMessages(fm_review_import(f))$log
  expect_identical(lg$copied_from[lg$query_code == "D013"], "D009")
})
