test_that("fm_write_qc writes summary + one sheet per check, and CSVs", {
  skip_if_not_installed("openxlsx")
  f <- tempfile(fileext = ".xlsx"); d <- tempfile()
  chk <- list(
    fm_qc_check("conflicts", "Codes with two names.",
                data.frame(code = c("01", "01"), name = c("a", "b"))),
    fm_qc_check("empty", "Nothing found.", data.frame(code = character(0)),
                type = "summary", level = "stop", action = "Must be empty."))
  s <- fm_write_qc(chk, f, csv_dir = d)
  expect_identical(openxlsx::getSheetNames(f),
                   c("summary", "conflicts", "empty"))
  expect_identical(s$n_rows, c(2, 0))
  expect_identical(s$type, c("detail", "summary"))
  expect_identical(s$level, c("review", "stop"))
  expect_identical(s$action, c("", "Must be empty."))
  expect_named(s, c("check", "level", "n_rows", "action", "description",
                    "type", "sheet"))
  x <- openxlsx::read.xlsx(f, "conflicts")
  expect_identical(x$code, c("01", "01"))
  expect_true(all(file.exists(file.path(d, c(
    "conflicts.csv", "empty.csv",
    sub("[.]xlsx$", "_summary.csv", basename(f))
  )))))
  expect_identical(readLines(file.path(d, "empty.csv")), '"code"')
})

test_that("fm_qc_check validates names", {
  expect_error(fm_qc_check("bad name", "x", data.frame()))
  expect_error(fm_qc_check(strrep("a", 32), "x", data.frame()))
  expect_error(fm_qc_check("a", "x", data.frame(), level = "maybe"))
  expect_error(fm_write_qc(list(fm_qc_check("a", "x", data.frame()),
                                fm_qc_check("A", "y", data.frame())),
                           tempfile()))
})
