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

test_that("export -> review -> import round trip updates the decision log", {
  f <- tempfile(fileext = ".xlsx")
  rev <- suppressMessages(fm_review_export(m, f))
  expect_true(file.exists(f))
  expect_true(all(c("select_final", "match_code", "manual_ref_code") %in%
                    names(rev)))
  expect_true(any(rev$row_type == "manual_entry"))

  # simulate a reviewer
  x <- openxlsx::read.xlsx(f, "review")
  x$select_final <- NA; x$match_code <- NA
  i1 <- which(x$query_code == "D002" & x$ref_name == "Hen eggs")
  # form gap: poached
  x$select_final[i1] <- 1; x$match_code[i1] <- 2
  i2 <- which(x$query_code == "D003" & x$rank == 1)
  # proxy without comment -> error
  x$select_final[i2] <- 1; x$match_code[i2] <- 4
  i3 <- which(x$query_code == "D009" & x$row_type == "manual_entry")
  x$select_final[i3] <- 1; x$match_code[i3] <- 1
  x$manual_ref_code[i3] <- "R017"
  wb <- openxlsx::loadWorkbook(f)
  openxlsx::writeData(wb, "review", x)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)

  logf <- tempfile(fileext = ".csv")
  res <- suppressMessages(fm_review_import(f, reference_version = "test",
                                           log_file = logf))
  expect_identical(res$report$status[res$report$query_code == "D002"],
                   "imported")
  expect_identical(res$report$status[res$report$query_code == "D003"], "error")
  expect_identical(res$report$status[res$report$query_code == "D009"],
                   "imported")
  expect_identical(res$log$ref_code[res$log$query_code == "D009"], "R017")
  expect_identical(res$log$ref_code[res$log$query_code == "D002"], "R003")

  # next round leaves out decided items
  f2 <- tempfile(fileext = ".xlsx")
  rev2 <- suppressMessages(fm_review_export(m, f2, decision_log = logf,
                                            round = 2))
  expect_false(any(rev2$query_code %in% c("D002", "D009")))
  expect_true("D003" %in% rev2$query_code)
})

test_that("export: candidate flag, dropped columns and reference-list sheet", {
  f <- tempfile(fileext = ".xlsx")
  rl <- data.frame(code = r$code, name = r$name)
  expect_warning({
    rev <- suppressMessages(fm_review_export(
      m, f, ref_list = rl, ref_list_sheet = "ref_items",
      drop = c("state_.*", "channel", "select_final"),
      candidate_flag = "ref_candidate"
    ))
  }, "always-kept")
  expect_true(all(rev$ref_candidate %in% c("yes", "no")))
  expect_false("no_identity_candidate" %in% names(rev))
  expect_false(any(grepl("^state_", names(rev))))
  expect_false("channel" %in% names(rev))
  # always kept
  expect_true("select_final" %in% names(rev))
  expect_true("ref_items" %in% openxlsx::getSheetNames(f))
  expect_identical(nrow(openxlsx::read.xlsx(f, "ref_items")), nrow(rl))
  no <- unique(m$no_identity_match$code)
  if (length(no)) {
    expect_true(all(rev$ref_candidate[rev$query_code %in% no] == "no"))
  }
})

test_that(
  "query_code and rank can be dropped; import reads query_code from review_id",
  {
    f <- tempfile(fileext = ".xlsx")
    rev <- suppressMessages(fm_review_export(
      m, f, drop = c("query_code", "rank", "total")
    ))
    expect_false(any(c("query_code", "rank", "total") %in% names(rev)))
    x <- openxlsx::read.xlsx(f, "review")
    i <- which(x$review_id == "D009|manual")
    x$select_final[i] <- 1; x$match_code[i] <- 1; x$manual_ref_code[i] <- "R017"
    wb <- openxlsx::loadWorkbook(f)
    openxlsx::writeData(wb, "review", x)
    openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
    res <- suppressMessages(fm_review_import(f, reference_version = "test"))
    expect_identical(res$report$status[res$report$query_code == "D009"],
                     "imported")
    expect_identical(res$log$ref_code[res$log$query_code == "D009"], "R017")
  }
)

test_that("col_order puts the named columns first", {
  f <- tempfile(fileext = ".xlsx")
  rev <- suppressMessages(fm_review_export(
    m, f,
    col_order = c("review_id", "query_name", "select_final", "not_a_column")
  ))
  expect_identical(names(rev)[1:3],
                   c("review_id", "query_name", "select_final"))
  expect_identical(names(openxlsx::read.xlsx(f, "review"))[1:3],
                   c("review_id", "query_name", "select_final"))
})

test_that(
  "workbook: sheet order, metadata sheet, general reference-list name",
  {
    f <- tempfile(fileext = ".xlsx")
    rl <- data.frame(code = r$code, name = r$name, group = "g")
    suppressMessages(fm_review_export(
      m, f, ref_list = rl,
      query_info = data.frame(code = q$code, local = "x"),
      list_labels = c(query = "diet food items", ref = "outlet foods"),
      column_notes = c(query_local = "Local name of the diet item.",
                       group = "Food group of the outlet food.")
    ))
    expect_identical(openxlsx::getSheetNames(f),
                     c("metadata", "instructions", "review", "match_codes",
                       "reference_list", "settings"))
    md <- openxlsx::read.xlsx(f, "metadata", colNames = FALSE,
                              skipEmptyRows = FALSE)
    txt <- unlist(md)
    expect_true(any(grepl("diet food items: the items that need a match", txt,
                          fixed = TRUE)))
    expect_true(any(grepl(
      paste0("outlet foods: the items the query items can be ",
             "matched to"),
      txt, fixed = TRUE
    )))
    rv <- openxlsx::read.xlsx(f, "review")
    # every review column explained
    expect_true(all(names(rv) %in% txt))
    expect_true("Local name of the diet item." %in% txt)
    expect_true("Food group of the outlet food." %in% txt)
    # all known here
    expect_false(any(grepl("Column added by the workflow script", txt,
                           fixed = TRUE)))
    st <- openxlsx::read.xlsx(f, "settings")
    expect_identical(st$value[st$setting == "reference_list_sheet"],
                     "reference_list")
    ins <- openxlsx::read.xlsx(f, "instructions")$instructions
    expect_false(any(grepl("diet item", ins, fixed = TRUE) &
                       !grepl("diet food items", ins, fixed = TRUE)))
    expect_error(suppressMessages(fm_review_export(
      m, tempfile(fileext = ".xlsx"), list_labels = c(query = "a")
    )), "list_labels")
    expect_error(suppressMessages(fm_review_export(
      m, tempfile(fileext = ".xlsx"),
      list_labels = c(query = "a", reference = "b")
    )), "`ref`")
    expect_error(suppressMessages(fm_review_export(
      m, tempfile(fileext = ".xlsx"), ref_list = rl, ref_list_sheet = "review"
    )), "ref_list_sheet")
  }
)
