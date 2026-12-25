# Quality-check (QC) workbook: one summary sheet plus one sheet per check
# with the observed rows. Stata twin: fm_qc_init / fm_qc_add / fm_export_qc
# in Dofiles/Function_dofiles/foodmatchr_stata/fm_export_qc.do.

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
#' `<check>.csv` (with [fm_write_csv()]) and the summary as
#' `<workbook name>_summary.csv`;
#' these are the files compared with the Stata output.
#'
#' Stata twin: `fm_qc_init`, then `fm_qc_add name, description() type()
#' level() action() csvdir()` after each check (with the observed rows in
#' memory), then
#' `fm_export_qc using file.xlsx [, csvdir()]`.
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
  for (k in checks) fm_write_csv(k$data, file.path(csv_dir,
                                                   paste0(k$name, ".csv")))
  fm_write_csv(smry, file.path(csv_dir, sub("[.]xlsx$", "_summary.csv",
                                            basename(file))))
}

# one sheet: empty text as blank cells (as Stata writes it), bold header,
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

#' Stable ids from a registry file (e.g. pseudo codes for "other, specify"
#' foods)
#'
#' Gives each key (for example the name key of a typed food name) an id that
#' stays the same every time the script runs. Keys already in the registry
#' keep their id. New keys get the next numbers, in the row order of `items`,
#' and are added to the registry with `date_first_seen`. Ids are never
#' renumbered or reused; keys no longer in the data stay in the registry.
#' The file is written only when there are new keys.
#'
#' Registry columns: `id`, `key`, the `keep` columns (as first seen) and
#' `date_first_seen`; all text.
#'
#' Stata twin: `fm_registry_ids, key(var) file() prefix() [width() keep()
#' idname() date()]` (`foodmatchr_stata/fm_registry_ids.do`).
#'
#' @param items Data frame, one row per key, in the order new keys should be
#'   numbered.
#' @param key Name of the key column (text, not empty).
#' @param file Registry CSV file; created if it does not exist.
#' @param prefix Id prefix, e.g. `"VN_OTH"`.
#' @param width Digits of the number (zero-padded).
#' @param keep Columns of `items` recorded in the registry for new keys.
#' @param id_name Name of the id column added to `items`.
#' @param date Date written for new keys (`YYYY-MM-DD`).
#' @return `items` with the id column and `registry_new` (1 = id added in
#'   this run).
#' @export
#' @examples
#' f <- tempfile(fileext = ".csv")
#' fm_registry_ids(data.frame(key = c("banh mi", "che")), "key", f, "VN_OTH")
#' fm_registry_ids(data.frame(key = c("xoi", "banh mi")), "key", f, "VN_OTH")
fm_registry_ids <- function(items, key, file, prefix, width = 3, keep = NULL,
                            id_name = "id", date = format(Sys.Date())) {
  k <- as.character(items[[key]])
  if (anyNA(k) || any(k == "") || anyDuplicated(k))
    stop("`key` must be unique and not empty.", call. = FALSE)
  reg <- .fm_registry_read(file, c("id", "key", keep, "date_first_seen"),
                           prefix)
  new <- !(k %in% reg$key)
  if (any(new)) {
    reg <- rbind(reg, .fm_registry_new(reg, items, k[new], new, keep, prefix,
                                       width, date))
    dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
    fm_write_csv(reg, file)
  }
  items[[id_name]] <- reg$id[match(k, reg$key)]
  items$registry_new <- as.integer(new)
  items
}

# the registry (empty if the file does not exist), checked
.fm_registry_read <- function(file, cols, prefix) {
  reg <- if (file.exists(file)) {
    utils::read.csv(file, colClasses = "character", fileEncoding = "UTF-8",
                    na.strings = character(0))
  } else as.data.frame(stats::setNames(replicate(length(cols), character(0),
                                                 simplify = FALSE), cols))
  if (!identical(names(reg), cols)) stop("Registry columns must be: ",
                                         toString(cols), call. = FALSE)
  pat <- paste0("^", prefix, "[0-9]+$")
  if (anyDuplicated(reg$key) || anyDuplicated(reg$id) ||
      !all(grepl(pat, reg$id)))
    stop("Registry has duplicate keys or ids, or ids without the prefix: ",
         file, call. = FALSE)
  reg
}

# registry rows of the new keys, numbered after the largest id
.fm_registry_new <- function(reg, items, keys, new, keep, prefix, width,
                             date) {
  n0 <- if (nrow(reg)) max(as.integer(substring(reg$id,
                                                nchar(prefix) + 1))) else 0L
  add <- data.frame(id = paste0(prefix, formatC(n0 + seq_along(keys),
                                                width = width, flag = "0")),
                    key = keys, stringsAsFactors = FALSE)
  for (v in keep) add[[v]] <- as.character(items[[v]][new])
  add$date_first_seen <- date
  add
}
