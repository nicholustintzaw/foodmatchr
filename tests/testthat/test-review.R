skip_if_not_installed("openxlsx")

ex <- function(f) read.csv(system.file("extdata", "examples", f, package = "foodmatchr"),
                           colClasses = "character")
q <- fm_facets(ex("example_diet.csv"), source = "diet")
r <- fm_facets(ex("example_reference.csv"), source = "reference")
m <- fm_match(q, r, identity_min = 0.3, k = 3)

test_that("export -> review -> import round trip updates the decision log", {
  f <- tempfile(fileext = ".xlsx")
  rev <- suppressMessages(fm_review_export(m, f))
  expect_true(file.exists(f))
  expect_true(all(c("select_final", "match_code", "manual_ref_code") %in% names(rev)))
  expect_true(any(rev$row_type == "manual_entry"))

  # simulate a reviewer
  x <- openxlsx::read.xlsx(f, "review")
  x$select_final <- NA; x$match_code <- NA
  i1 <- which(x$query_code == "D002" & x$ref_name == "Hen eggs")
  x$select_final[i1] <- 1; x$match_code[i1] <- 2                  # form gap: poached
  i2 <- which(x$query_code == "D003" & x$rank == 1)
  x$select_final[i2] <- 1; x$match_code[i2] <- 4                  # proxy without comment -> error
  i3 <- which(x$query_code == "D009" & x$row_type == "manual_entry")
  x$select_final[i3] <- 1; x$match_code[i3] <- 1; x$manual_ref_code[i3] <- "R017"
  wb <- openxlsx::loadWorkbook(f)
  openxlsx::writeData(wb, "review", x)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)

  logf <- tempfile(fileext = ".csv")
  res <- suppressMessages(fm_review_import(f, reference_version = "test", log_file = logf))
  expect_equal(res$report$status[res$report$query_code == "D002"], "imported")
  expect_equal(res$report$status[res$report$query_code == "D003"], "error")
  expect_equal(res$report$status[res$report$query_code == "D009"], "imported")
  expect_equal(res$log$ref_code[res$log$query_code == "D009"], "R017")
  expect_equal(res$log$ref_code[res$log$query_code == "D002"], "R003")

  # next round leaves out decided items
  f2 <- tempfile(fileext = ".xlsx")
  rev2 <- suppressMessages(fm_review_export(m, f2, decision_log = logf, round = 2))
  expect_false(any(rev2$query_code %in% c("D002", "D009")))
  expect_true("D003" %in% rev2$query_code)
})
