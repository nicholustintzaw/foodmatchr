# Quality-check (QC) workbook: one summary sheet plus one sheet per check
# with the observed rows.

#' One quality check: name, review level, action, description and the observed
#' rows
#'
#' @param name Check name: letters, digits and `_`, at most 31 characters
#'   (it is also the sheet name and the CSV file name).
#' @param description One sentence: what the check looks for and what a row is.
#' @param data Data frame with the observed rows (all rows, not a sample). A
#'   check with no problems has 0 rows.
#' @param type `"detail"` (one row per observed record or item) or
#'   `"summary"` (counts or shares).
#' @param level What the reviewer does with it: `"stop"` (must have 0 rows;
#'   the script stops otherwise), `"review"` (look at the rows) or `"info"`
#'   (for reference).
#' @param action One line: what to look for or do with the rows.
#' @return A list of class `fm_qc_check`.
#' @export
#' @examples
#' fm_qc_check("code_name_conflicts",
#'             "Codes with more than one name; one row per record.",
#'             data.frame(code = c("01", "01"), name = c("rice", "rice white")),
#'             level = "review",
#'             action = "Decide which name is right for each code.")
fm_qc_check <- function(name, description, data, type = c("detail", "summary"),
                        level = c("review", "stop", "info"), action = "") {
  type <- match.arg(type)
  level <- match.arg(level)
  if (!is.character(action) || length(action) != 1 || is.na(action))
    stop("`action` must be one text value.", call. = FALSE)
  if (!is.character(name) || length(name) != 1 ||
      !grepl("^[A-Za-z0-9_]{1,31}$", name))
    stop("`name` must be letters, digits or _, at most 31 characters: ", name,
         call. = FALSE)
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  rownames(data) <- NULL
  structure(list(name = name, description = as.character(description),
                 type = type, level = level, action = action, data = data),
            class = "fm_qc_check")
}

#' Write a QC workbook (summary sheet + one sheet per check) and CSV files
#'
#' The first sheet, `summary`, has one row per check: `check`, `level`
#' (stop / review / info), `n_rows` (observed rows on that check's sheet),
#' `action`, `description`, `type` and `sheet`.
#' Each check then has its own sheet with all its observed rows (header only
#' when there are none). With `csv_dir`, each check is also written as
#' `<check>.csv` and the summary as `<workbook name>_summary.csv` (UTF-8,
#' missing values as empty cells).
#'
#' @param checks List of [fm_qc_check()] objects, in sheet order.
#' @param file Path of the `.xlsx` workbook.
#' @param csv_dir Optional folder for the CSV files.
#' @return The summary data frame, invisibly.
#' @export
#' @examples
#' f <- tempfile(fileext = ".xlsx")
#' chk <- list(
#'   fm_qc_check("code_name_conflicts",
#'               "Codes with more than one name; one row per record.",
#'               data.frame(code = c("01", "01"),
#'                          name = c("rice", "rice white"))),
#'   fm_qc_check("missing_names", "Records with an empty name.",
#'               data.frame(code = character(0), name = character(0))))
#' if (requireNamespace("openxlsx", quietly = TRUE)) fm_write_qc(chk, f)
fm_write_qc <- function(checks, file, csv_dir = NULL) {
  if (inherits(checks, "fm_qc_check")) checks <- list(checks)
  ok <- vapply(checks, inherits, logical(1), what = "fm_qc_check")
  if (!all(ok)) stop("All `checks` must be made with fm_qc_check().",
                     call. = FALSE)
  nm <- vapply(checks, `[[`, character(1), "name")
  if (anyDuplicated(tolower(nm)) || any(tolower(nm) == "summary"))
    stop("Check names must be unique and not 'summary'.", call. = FALSE)
  smry <- .fm_qc_index(checks, nm)
  if (!is.null(csv_dir)) .fm_qc_write_csv(checks, smry, csv_dir, file)
  if (!requireNamespace("openxlsx", quietly = TRUE))
    stop("Package 'openxlsx' is needed.", call. = FALSE)
  wb  <- openxlsx::createWorkbook()
  hdr <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#D9D9D9")
  .fm_qc_put_sheet(wb, "summary", smry, hdr)
  openxlsx::setColWidths(wb, "summary", cols = c(1, 4, 5),
                         widths = c(32, 70, 70))
  for (k in checks) .fm_qc_put_sheet(wb, k$name, k$data, hdr)
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(smry)
}

# summary sheet: one row per check
.fm_qc_index <- function(checks, nm) {
  or_default <- function(v, default) if (is.null(v)) default else v
  data.frame(
    check       = nm,
    level       = vapply(checks, function(k) or_default(k$level, "review"),
                         character(1)),
    n_rows      = vapply(checks, function(k) nrow(k$data), numeric(1)),
    action      = vapply(checks, function(k) or_default(k$action, ""),
                         character(1)),
    description = vapply(checks, `[[`, character(1), "description"),
    type        = vapply(checks, `[[`, character(1), "type"),
    sheet       = nm,
    stringsAsFactors = FALSE)
}

# one CSV per check and the summary as <file>_summary.csv
.fm_qc_write_csv <- function(checks, smry, csv_dir, file) {
  dir.create(csv_dir, showWarnings = FALSE, recursive = TRUE)
  for (k in checks) .fm_csv(k$data, file.path(csv_dir,
                                              paste0(k$name, ".csv")))
  .fm_csv(smry, file.path(csv_dir, sub("[.]xlsx$", "_summary.csv",
                                       basename(file))))
}

# a CSV file: UTF-8, no row names, missing values as empty cells
.fm_csv <- function(x, file) {
  utils::write.csv(x, file, row.names = FALSE, fileEncoding = "UTF-8",
                   na = "")
}

# one sheet: empty text as blank cells, bold header,
# filter and frozen first row
.fm_qc_put_sheet <- function(wb, sheet, d, hdr) {
  openxlsx::addWorksheet(wb, sheet)
  d[] <- lapply(d, function(v) if (is.character(v))
    replace(v, !is.na(v) & v == "", NA) else v)
  openxlsx::writeData(wb, sheet, d, withFilter = ncol(d) > 0)
  if (ncol(d) > 0) {
    openxlsx::addStyle(wb, sheet, hdr, rows = 1, cols = seq_len(ncol(d)))
    openxlsx::freezePane(wb, sheet, firstRow = TRUE)
  }
  invisible(wb)
}
