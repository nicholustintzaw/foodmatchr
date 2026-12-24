# Workflow helpers used around the matching: name keys, name similarity,
# nearest name, flagged shares by group, CSV output.
# Each has a Stata twin with the same rules and output, in
# Dofiles/Function_dofiles/foodmatchr_stata/ (namesim:
# Function_dofiles/02_namesim.do).

#' Name key for comparing names (any script)
#'
#' Lower case; every run of characters that is not a letter or a digit becomes
#' one blank; blanks trimmed. Letters of any script (Amharic, Vietnamese) and
#' digits are kept. This differs from [fm_clean()], which is used inside
#' matching and keeps only the ASCII letters a-z.
#'
#' Stata twin: `fm_name_key newvar, from(strvar)` (= the `clean` option of
#' `namesim`).
#'
#' @param x Character vector.
#' @return Character vector of the same length.
#' @export
#' @examples
#' fm_name_key(c("Rice, white (raw)", "  Teff-flour "))
fm_name_key <- function(x) {
  x <- gsub("[^\\p{L}\\p{N}]+", " ", tolower(as.character(x)), perl = TRUE)
  trimws(gsub(" +", " ", x))
}

#' Similarity of two name vectors, row by row
#'
#' * `similarity` = 1 - edit distance / length of the longer name (characters;
#'   Levenshtein); `NA` when both names are empty.
#' * `token` = share of the words of the shorter name found in the longer one;
#'   `NA` when the shorter name has no words.
#'
#' Stata twin: `namesim a b, similarity() token() [clean]`
#' (`Function_dofiles/02_namesim.do`).
#'
#' @param a,b Character vectors of the same length.
#' @param clean If `TRUE`, both are first passed through [fm_name_key()].
#' @return A data frame with columns `similarity` and `token`.
#' @export
#' @examples
#' fm_namesim(c("rice", "teff flour"), c("rice white", "flour of teff"))
fm_namesim <- function(a, b, clean = FALSE) {
  stopifnot(length(a) == length(b))
  a <- as.character(a); b <- as.character(b)
  if (clean) { a <- fm_name_key(a); b <- fm_name_key(b) }
  la <- nchar(a, type = "chars"); lb <- nchar(b, type = "chars")
  m <- pmax(la, lb)
  lev <- mapply(function(x, y) drop(utils::adist(x, y)), a, b,
                USE.NAMES = FALSE)
  sim <- ifelse(m == 0, NA_real_, 1 - lev / m)
  tok <- mapply(function(x, y) {
    ta <- strsplit(x, " ", fixed = TRUE)[[1]]; ta <- ta[ta != ""]
    tb <- strsplit(y, " ", fixed = TRUE)[[1]]; tb <- tb[tb != ""]
    if (length(ta) > length(tb)) { tt <- ta; ta <- tb; tb <- tt }
    if (length(ta) == 0) NA_real_ else sum(ta %in% tb) / length(ta)
  }, a, b, USE.NAMES = FALSE)
  data.frame(similarity = as.numeric(sim), token = as.numeric(tok))
}

#' Most similar name in another list
#'
#' For each row of `query`, the row of `ref` with the most similar name (names
#' compared after [fm_name_key()] with [fm_namesim()]). Best = highest
#' similarity, then highest word share, then the first reference code (byte
#' order). Use it, for example, to suggest a questionnaire item for each
#' "other, specify" food, or to find near-duplicates.
#'
#' Stata twin: `fm_nearest, id() name() flag() saving()` (query = rows with
#' flag = 1, reference = rows with flag = 0).
#'
#' @param query,ref Data frames with a code and a name column.
#' @param code,name Column names (the same in both).
#' @param digits Decimals of the scores, which are returned as text.
#' @return A data frame: `<code>`, `best_<code>`, `best_<name>`, `similarity`,
#'   `token`.
#' @export
#' @examples
#' q <- data.frame(id = "9", name = "Tea leaves")
#' r <- data.frame(id = c("1", "2"), name = c("Coffee", "Tea, leaves"))
#' fm_nearest(q, r, code = "id", name = "name")
fm_nearest <- function(query, ref, code, name, digits = 4) {
  out_names <- c(code, paste0("best_", code), paste0("best_", name),
                 "similarity", "token")
  if (nrow(query) == 0) {
    out <- as.data.frame(matrix(character(0), 0, 5), stringsAsFactors = FALSE)
    names(out) <- out_names
    return(out)
  }
  pr <- merge(data.frame(qc = as.character(query[[code]]),
                         a = fm_name_key(query[[name]]),
                         stringsAsFactors = FALSE),
              data.frame(rc = as.character(ref[[code]]),
                         rn = as.character(ref[[name]]),
                         b = fm_name_key(ref[[name]]),
                         stringsAsFactors = FALSE), by = NULL)
  s <- fm_namesim(pr$a, pr$b)
  pr$sim <- s$similarity; pr$tok <- s$token
  pr <- pr[order(pr$qc, -pr$sim, -pr$tok, pr$rc, method = "radix"), ]
  pr <- pr[!duplicated(pr$qc), ]
  out <- data.frame(pr$qc, pr$rc, pr$rn, fm_format_num(pr$sim, digits),
                    fm_format_num(pr$tok, digits),
                    stringsAsFactors = FALSE)
  names(out) <- out_names
  rownames(out) <- NULL
  out
}

#' Records and units with a flag, by group
#'
#' For data with one row per record (for example outlet x food), the number
#' and share (%) of records with `flag = 1`, and of units (for example
#' outlets) with at least one such record: one row per group (byte order),
#' then a last row for all groups.
#'
#' Stata twin: `fm_flag_share, group() unit() flag() saving() [groupname()
#' flaglabel() unitlabel() alllabel()]`.
#'
#' @param data A data frame.
#' @param group,unit,flag Column names; `flag` is 0/1.
#' @param group_name Name of the group column in the output.
#' @param flag_label,unit_label Words used in the output column names.
#' @param all_label Group label of the last row.
#' @return A data frame: `<group_name>`, `n_records`, `n_records_<flag>`,
#'   `pct_records_<flag>`, `n_<unit>s`, `n_<unit>s_<flag>`,
#'   `pct_<unit>s_<flag>`
#'   (percentages as text, 1 decimal).
#' @export
#' @examples
#' d <- data.frame(module = c("A", "A", "B"), outlet = c(1, 2, 1),
#'                 other = c(1, 0, 0))
#' fm_flag_share(d, "module", "outlet", "other", flag_label = "other",
#'               unit_label = "outlet")
fm_flag_share <- function(data, group, unit, flag, group_name = group,
                          flag_label = "flag",
                          unit_label = "unit", all_label = "All") {
  g <- as.character(data[[group]]); u <- data[[unit]]
  f <- as.numeric(data[[flag]])
  one <- function(i, lab) {
    nu <- length(unique(u[i])); nuf <- length(unique(u[i][f[i] == 1]))
    out <- data.frame(lab, sum(i), sum(f[i] == 1),
                      fm_format_num(100 * sum(f[i] == 1) / sum(i), 1),
                      nu, nuf, fm_format_num(100 * nuf / nu, 1),
                      stringsAsFactors = FALSE)
    names(out) <- c(group_name, "n_records", paste0("n_records_", flag_label),
                    paste0("pct_records_", flag_label),
                    paste0("n_", unit_label, "s"),
                    paste0("n_", unit_label, "s_", flag_label),
                    paste0("pct_", unit_label, "s_", flag_label))
    out
  }
  gs <- sort(unique(g), method = "radix")
  rbind(do.call(rbind, lapply(gs, function(x) one(g == x, x))),
        one(rep(TRUE, length(g)), all_label))
}

#' Number to text with fixed decimals
#'
#' `NA` becomes `""`. Used so that R and Stata write the same text
#' (Stata: `string(x, "%12.<d>f")`).
#'
#' @param x Numeric vector.
#' @param digits Number of decimals.
#' @return Character vector.
#' @export
#' @examples
#' fm_format_num(c(0.1875, NA), 3)
fm_format_num <- function(x, digits)
  ifelse(is.na(x), "", sprintf(paste0("%.", digits, "f"), x))

#' Write a CSV file (UTF-8, empty cells for missing values)
#'
#' Stata twin: `fm_export_csv using file` (writes the header even when there
#' are no rows).
#'
#' Numbers are never written in scientific notation: a code such as 100000
#' is written `100000`, not `1e+05`, as Stata writes it. Other numbers are
#' written as `utils::write.csv()` writes them (up to 15 significant digits).
#'
#' @param x A data frame.
#' @param file File path.
#' @return `file`, invisibly.
#' @examples
#' x <- data.frame(code = c(100000, 2048, 31),
#'                 name = c("Sugar", "Wheat flour", NA),
#'                 share = c(1, 0.5, 0.25))
#' f <- fm_write_csv(x, tempfile(fileext = ".csv"))
#' readLines(f)   # 100000 (not 1e+05); a missing value is an empty cell
#' @export
fm_write_csv <- function(x, file) {
  rownames(x) <- NULL
  op <- options(scipen = 999)
  on.exit(options(op), add = TRUE)
  utils::write.csv(x, file, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  invisible(file)
}
