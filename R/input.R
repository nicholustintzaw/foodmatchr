#' Check a food list before matching (step 0)
#'
#' The matching step expects each food list to arrive with **an English food
#' name in one column and any local-language name in a separate column**.
#' Preparing these columns is the user's job, done before matching. This
#' function checks the result and reports problems; it changes nothing.
#'
#' Checks:
#' * the code and name columns exist, and codes are stored as text, which
#'   protects leading zeros;
#' * names are present;
#' * each code has one name and each name has one code;
#' * the English name has no non-Latin script (for example Amharic or Thai)
#'   and no bilingual pattern such as `"Papaya, fresh/ ..."`. Accented Latin
#'   letters are reported separately, because they can be Vietnamese names
#'   left untranslated.
#'
#' @param data A data frame (one row per food item).
#' @param code Name of the food-code column.
#' @param name Name of the English food-name column.
#' @param name_local Optional name of the local-language name column.
#'
#' @return Invisibly, a data frame of issues with columns `row`, `code`,
#'   `check` and `detail`, of class `fm_input_check`. A summary is printed
#'   when the function runs, and again (with the first rows) when the result
#'   is printed.
#' @export
#' @examples
#' diet <- read.csv(system.file("extdata", "examples", "example_diet.csv",
#'                              package = "foodmatchr"),
#'                  colClasses = "character")
#' fm_check_input(diet, code = "code", name = "name_en",
#'                name_local = "name_local")
fm_check_input <- function(data, code, name, name_local = NULL) {
  stopifnot(is.data.frame(data))
  cols <- c(code, name, name_local)
  absent <- setdiff(cols, names(data))
  if (length(absent)) stop("Column(s) not found: ", toString(absent),
                           call. = FALSE)
  nm <- as.character(data[[name]])
  issue <- function(rows, check, detail)
    .fm_input_issue(data[[code]], rows, check, detail)

  # code <-> name consistency
  key <- unique(data.frame(c = as.character(data[[code]]), n = nm,
                           stringsAsFactors = FALSE))
  multi_name <- key$c[duplicated(key$c)]
  multi_code <- key$n[duplicated(key$n)]
  sc <- .fm_script_flags(nm)

  # the checks, in report order; checks with no rows give NULL and are
  # skipped by rbind()
  issues <- list(
    if (!is.character(data[[code]]))
      issue(seq_len(nrow(data)), "code_not_text",
            paste0("Code column is not character; leading zeros may be ",
                   "lost. Read with colClasses = 'character'.")),
    issue(which(is.na(nm) | trimws(nm) == ""), "missing_name",
          "English name is empty"),
    issue(which(data[[code]] %in% multi_name), "code_multiple_names",
          "Same code carries different names"),
    issue(which(nm %in% multi_code), "name_multiple_codes",
          "Same name carries different codes"),
    issue(which(sc$non_latin), "non_latin_in_english",
          "Non-Latin script in English name; move it to the local-name column"),
    issue(which(sc$accented), "accented_in_english",
          paste0("Accented letters in English name; check it is not an ",
                 "untranslated local name")),
    issue(which(sc$bilingual), "bilingual_name",
          "Looks like 'English / local' in one field; split into two columns"))
  out <- .fm_input_bind(Filter(Negate(is.null), issues))
  .fm_input_report(out, nrow(data))
  class(out) <- c("fm_input_check", "data.frame")
  invisible(out)
}

# one check's rows as a data frame, or NULL when the check finds none
.fm_input_issue <- function(codes, rows, check, detail) {
  if (!length(rows)) return(NULL)
  data.frame(row = rows, code = as.character(codes[rows]),
             check = check, detail = detail, stringsAsFactors = FALSE)
}

# script checks on the English name: non-Latin letters, accented Latin
# letters (incl. Vietnamese) and 'English / local' in one field
.fm_script_flags <- function(nm) {
  nm_utf8 <- enc2utf8(ifelse(is.na(nm), "", nm))
  latin_ext <- "\\x{00C0}-\\x{024F}\\x{1E00}-\\x{1EFF}"
  non_latin <- grepl(paste0("(*UTF8)[^\\x{0001}-\\x{007F}", latin_ext, "]"),
                     nm_utf8, perl = TRUE)
  list(non_latin = non_latin,
       accented = !non_latin & grepl(paste0("(*UTF8)[", latin_ext, "]"),
                                     nm_utf8, perl = TRUE),
       bilingual = grepl("(*UTF8)/\\s*[^\\x{0001}-\\x{007F}]", nm_utf8,
                         perl = TRUE))
}

.fm_input_bind <- function(issues) {
  if (length(issues)) return(do.call(rbind, issues))
  data.frame(row = integer(0), code = character(0), check = character(0),
             detail = character(0), stringsAsFactors = FALSE)
}

# short printed report: rows per check
.fm_input_report <- function(out, n) {
  cat("fm_check_input():", n, "rows checked\n")
  if (!nrow(out)) return(invisible(cat("  no issues found\n")))
  tab <- table(out$check)
  for (i in names(tab)) cat(sprintf("  %-24s %d row(s)\n", i, tab[[i]]))
  invisible(NULL)
}
