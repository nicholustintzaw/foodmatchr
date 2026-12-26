skip_if_not_installed("openxlsx")

# Earlier decisions as suggestions (fm_review_export(prior_decisions = ...)).
# k = 1, so some earlier reference items are not among the candidates.
ex <- function(f) {
  read.csv(system.file("extdata", "examples", f, package = "foodmatchr"),
           colClasses = "character")
}
ref <- ex("example_reference.csv")
q <- fm_facets(ex("example_diet.csv"), code = "code", name = "name_en",
               source = "diet")
r <- fm_facets(ref, code = "code", name = "name_en", source = "reference")
m <- fm_match(q, r, identity_min = 0.3, k = 1)

prior <- data.frame(
  query_name = c("Banana, ripe, raw", "beet root boiled",
                 "Milk, cow, whole, with sugar", "Fish, Salmon, grilled",
                 "Amaranth, red, boiled drained",
                 "Amaranth, red, boiled drained",
                 "Rice, white, boiled* (with salt)"),
  ref_code = c("R017", "R019", "R015", NA, "R007", "R008", "R999"),
  ref_name = c("Banana", "Beetroot", "Chocolate milk (high fat)", NA,
               "Red amaranth leaves", "Amaranth leaves", "Gone"),
  match_code = c(1, 2, 4, 9, 1, 2, 1),
  final_note = c("", "", "sweetened milk drink as proxy", "", "", "", ""),
  stringsAsFactors = FALSE)

export_prior <- function(...) {
  f <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f, prior_decisions = prior,
                                    prior_source = "GDQS 2025",
                                    ref_list = ref, ...))
  f
}

fill <- function(f, edit) {
  x <- openxlsx::read.xlsx(f, sheet = "review")
  x <- edit(x)
  wb <- openxlsx::loadWorkbook(f)
  openxlsx::writeData(wb, "review", x)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  f
}

pick <- function(x, id, code) {
  i <- match(id, x$review_id)
  x$select_final[i] <- 1
  x$match_code[i] <- code
  x
}

test_that("earlier decisions are read, labelled and checked", {
  pr <- .fm_read_prior(prior, "GDQS 2025", NULL)
  expect_named(pr, c("key", "ref_code", "ref_name", "label"))
  lab <- stats::setNames(pr$label, pr$ref_code)
  expect_identical(lab[["R017"]], "code 1 Exact or close match (GDQS 2025)")
  expect_match(lab[["R015"]], ": sweetened milk drink as proxy$")
  expect_message(.fm_read_prior(prior, "x", ref), "left out: R999")
  pr2 <- suppressMessages(.fm_read_prior(prior, "x", ref))
  expect_false("R999" %in% pr2$ref_code)
  csv <- tempfile(fileext = ".csv")
  write.csv(prior, csv, row.names = FALSE, na = "")
  expect_identical(nrow(.fm_read_prior(csv, "x", NULL)), nrow(pr))
  expect_error(.fm_read_prior(prior[, -1], "x", NULL), "query_name")
  expect_error(.fm_read_prior(1:3, "x", NULL), "data frame or a CSV")
})

test_that("export without prior_decisions is unchanged", {
  f <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f))
  x <- openxlsx::read.xlsx(f, sheet = "review")
  expect_false("prior_decision" %in% names(x))
  expect_false("prior_suggestion" %in% x$row_type)
})

test_that("export labels candidate and manual rows and adds suggestions", {
  f <- export_prior()
  x <- openxlsx::read.xlsx(f, sheet = "review")
  nm <- names(x)
  expect_identical(match("prior_decision", nm),
                   match("has_candidate", nm) + 1L)
  lab <- stats::setNames(x$prior_decision, x$review_id)
  expect_match(lab[["D009|r1"]], "^code 1 ")
  expect_match(lab[["D010|r1"]], "^code 2 ")     # name matched after cleaning
  expect_match(lab[["D003|manual"]], "^code 9 ")
  expect_true(is.na(lab[["D001|r1"]]))           # R999 left out
  pr <- x[which(x$row_type == "prior_suggestion"), ]
  expect_setequal(pr$review_id, c("D007|prior1", "D004|prior1"))
  expect_identical(pr$ref_code[pr$review_id == "D007|prior1"], "R015")
  expect_true(all(pr$rank == 98))
  expect_identical(x$review_id[x$query_code == "D007"],
                   c("D007|r1", "D007|prior1", "D007|manual"))
  expect_true(all(is.na(x$select_final)))
  ins <- openxlsx::read.xlsx(f, sheet = "instructions")$instructions
  expect_length(grep("prior_decision", ins, fixed = TRUE), 1)
  meta <- openxlsx::read.xlsx(f, sheet = "metadata", colNames = FALSE)
  expect_true("prior_decision" %in% meta[[1]])
})

test_that("several earlier decisions on one row are joined", {
  two <- rbind(prior[1, ], prior[1, ])
  two$match_code[2] <- 2
  rv <- .fm_add_prior(.fm_review_rows(m, "has_candidate"),
                      .fm_read_prior(two, "x", NULL), "has_candidate")
  lab <- rv$prior_decision[rv$query_code == "D009" &
                             rv$row_type == "candidate"]
  expect_match(lab, "^code 1 .*; code 2 ")
})

test_that("no matching name: column empty, no rows added", {
  none <- prior[1, ]
  none$query_name <- "Something else"
  rv <- .fm_add_prior(.fm_review_rows(m, "has_candidate"),
                      .fm_read_prior(none, "x", NULL), "has_candidate")
  expect_true(all(is.na(rv$prior_decision)))
  expect_false("prior_suggestion" %in% rv$row_type)
})

# every item: rank 1 with code 1, except the decisions set in `edit`
decided <- function(x) {
  for (qc in c("D001", "D002", "D005", "D006", "D008", "D009", "D010"))
    x <- pick(x, paste0(qc, "|r1"), 1)
  x <- pick(x, "D007|prior1", 4)
  x$comment[x$review_id == "D007|prior1"] <- "as in GDQS 2025"
  x$final_note[x$review_id == "D007|prior1"] <- "earlier proxy kept"
  x <- pick(x, "D003|manual", 9)
  x <- pick(x, "D004|r1", 9)       # unmatched on the labelled candidate
  x
}

test_that("source_row says whether the earlier decision was taken", {
  f <- fill(export_prior(), decided)
  lg <- suppressMessages(fm_review_import(f))$log
  src <- stats::setNames(lg$source_row, lg$query_code)
  expect_identical(src[["D009"]], "candidate = prior")
  expect_identical(src[["D010"]], "candidate = prior")   # other code
  expect_identical(src[["D007"]], "prior_suggestion")
  expect_identical(lg$ref_code[lg$query_code == "D007"], "R015")
  expect_identical(src[["D003"]], "manual_entry = prior")
  expect_identical(src[["D004"]], "candidate")           # code 9
  expect_identical(src[["D001"]], "candidate")
  expect_identical(lg$match_code[lg$query_code == "D010"], 1L)
})

test_that("consolidation keeps the combined source_row", {
  f <- fill(export_prior(), decided)
  fin <- suppressMessages(fm_review_consolidate(f))
  d <- fin$decisions
  expect_identical(nrow(d), 10L)
  expect_identical(d$source_row[d$query_code == "D007"], "prior_suggestion")
})

test_that("earlier decisions combine with name groups", {
  f <- fill(export_prior(group_repeats = TRUE), decided)
  x <- openxlsx::read.xlsx(f, sheet = "review")
  expect_true(all(c("name_group", "prior_decision") %in% names(x)))
  lg <- suppressMessages(fm_review_import(f))$log
  expect_identical(lg$source_row[lg$query_code == "D009"], "candidate = prior")
})

# ---- fm_review_qc(): decisions that differ from an earlier decision (#35) ----

qc_prior <- function(f) {
  qc <- suppressMessages(fm_review_qc(f))
  ck <- stats::setNames(qc$checks, vapply(qc$checks, `[[`, "", "name"))
  ck[["review_prior_differs"]]
}

test_that("QC lists items whose decision differs from the earlier one", {
  ck <- qc_prior(fill(export_prior(), decided))
  expect_identical(ck$level, "review")
  d <- ck$data
  expect_named(d, c("query_code", "query_name", "current_decision",
                    "prior_decision", "differs"))
  expect_setequal(d$query_code, c("D010", "D004"))
  dif <- stats::setNames(d$differs, d$query_code)
  expect_identical(dif[["D010"]], "other code")   # same item, code 1 not 2
  expect_identical(dif[["D004"]], "other item")   # unmatched, earlier R007
  expect_match(d$current_decision[d$query_code == "D010"], "\\(code 1\\)$")
  expect_match(d$prior_decision[d$query_code == "D010"], "^code 2 ")
  expect_match(d$prior_decision[d$query_code == "D004"], "; ")  # both shown
})

test_that("QC: agreeing with one of several earlier decisions is not listed", {
  ck <- qc_prior(fill(export_prior(), function(x) {
    x <- decided(x)
    x$select_final[x$review_id == "D004|r1"] <- NA
    x$match_code[x$review_id == "D004|r1"] <- NA
    x <- pick(x, "D004|manual", 2)
    x$manual_ref_code[x$review_id == "D004|manual"] <- "R008"
    x$manual_ref_name[x$review_id == "D004|manual"] <- "Amaranth leaves"
    x
  }))
  expect_false("D004" %in% ck$data$query_code)
})

test_that("QC: open items and items without an earlier decision are skipped", {
  ck <- qc_prior(fill(export_prior(), function(x) {
    x <- decided(x)
    x$select_final[x$query_code %in% "D010"] <- NA  # nolint: scalar_in_linter.
    x <- pick(x, "D001|r1", 4)
    x$comment[x$review_id == "D001|r1"] <- "x"
    x$final_note[x$review_id == "D001|r1"] <- "x"
    x
  }))
  expect_identical(ck$data$query_code, "D004")
})

test_that("QC without prior_decision column has no prior check", {
  f <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f))
  qc <- suppressMessages(fm_review_qc(f))
  expect_false("review_prior_differs" %in%
                 vapply(qc$checks, `[[`, "", "name"))
})

test_that("earlier match codes are read from the labels", {
  expect_identical(
    .fm_prior_label_codes(c("code 1 Exact (a); code 4 Proxy (b): note",
                            "code 9 Unmatched (a)")),
    list(c(1L, 4L), 9L))
})

# ---- decision log keeps the earlier decision (#38) ----

test_that("the log keeps all earlier decisions of each item", {
  lg <- suppressMessages(fm_review_import(fill(export_prior(), decided)))$log
  nm <- names(lg)
  expect_identical(match("prior_decision", nm), match("source_row", nm) + 1L)
  pd <- stats::setNames(lg$prior_decision, lg$query_code)
  expect_match(pd[["D010"]], "^code 2 ")             # code changed to 1
  expect_match(pd[["D004"]], "^code 1 .*; code 2 ")  # both earlier items
  expect_match(pd[["D003"]], "^code 9 ")
  expect_true(is.na(pd[["D002"]]))                   # no earlier decision
  expect_true(is.na(pd[["D001"]]))                   # R999 left out
})

test_that("consolidated decisions carry prior_decision", {
  d <- suppressMessages(fm_review_consolidate(fill(export_prior(),
                                                   decided)))$decisions
  expect_match(d$prior_decision[d$query_code == "D010"], "^code 2 ")
})

test_that("prior_decision comes after copied_from with name groups", {
  f <- fill(export_prior(group_repeats = TRUE), decided)
  nm <- names(suppressMessages(fm_review_import(f))$log)
  expect_identical(match("prior_decision", nm), match("copied_from", nm) + 1L)
})

test_that("log without prior_decision column is unchanged", {
  f <- tempfile(fileext = ".xlsx")
  suppressMessages(fm_review_export(m, f))
  f <- fill(f, function(x) pick(x, "D009|r1", 1))
  lg <- suppressMessages(fm_review_import(f))$log
  expect_false("prior_decision" %in% names(lg))
})
