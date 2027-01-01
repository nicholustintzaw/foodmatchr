#' Make a project copy of the lexicon
#'
#' Copies the lexicon tables shipped with the package into a folder of your
#' project, where you can add entries ([fm_lexicon_add()]) and read them with
#' `fm_lexicon(dir)`. Never edit the files inside the installed package: they
#' are replaced at the next update.
#'
#' The copy gets a small file `lexicon_info.txt` that records the package
#' version it was copied from and the date. [fm_lexicon_update()] uses it to
#' say which version a copy came from. The file is not a CSV file, so it does
#' not change the lexicon fingerprint (see [fm_lexicon()]).
#'
#' @param dir Folder for the copy. It is created if needed. A folder that
#'   already holds lexicon tables is not overwritten; use
#'   [fm_lexicon_update()] to bring an existing copy up to date.
#' @return `dir`, invisibly.
#' @seealso [fm_lexicon_add()], [fm_lexicon_update()],
#'   `vignette("lexicon", package = "foodmatchr")`.
#' @examples
#' my_lex <- file.path(tempdir(), "my_lexicon_copy")
#' unlink(my_lex, recursive = TRUE)
#' fm_lexicon_copy(my_lex)
#' list.files(my_lex)
#' @export
fm_lexicon_copy <- function(dir) {
  stopifnot(is.character(dir), length(dir) == 1)
  if (length(list.files(dir, pattern = "\\.csv$")))
    stop("'", dir, "' already holds lexicon tables. Use fm_lexicon_update() ",
         "to bring a project copy up to date, or choose another folder.",
         call. = FALSE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  files <- list.files(.fm_shipped_dir(), pattern = "\\.csv$",
                      full.names = TRUE)
  ok <- file.copy(files, dir)
  if (!all(ok)) stop("Could not copy the lexicon to '", dir, "'.",
                     call. = FALSE)
  .fm_info_write(dir, list(
    Lexicon = "project copy of the foodmatchr lexicon",
    Copied_from = paste("foodmatchr", .fm_pkg_version()),
    Copied_on = format(Sys.Date())))
  message("Copied ", length(files), " lexicon tables to '", dir, "'.")
  invisible(dir)
}

#' Add entries to a lexicon folder
#'
#' Adds rows to the tables of a project copy of the lexicon (see
#' [fm_lexicon_copy()]), after checking each row. Rows that fail a check are
#' not written; they are listed with the reason, and the other rows are still
#' added. Before a table is changed, the old file is saved to
#' `<dir>/backup/<table>_<date-time>.csv`; that folder is not read by
#' [fm_lexicon()].
#'
#' `rows` can be:
#'
#' * the output of [fm_lexicon_harvest()], after a reviewer filled in its
#'   columns `keep` (`"yes"` to add the row), `table`, `source` and `scope`.
#'   Rows for `synonyms` (`word` -> `canonical`) and `stopwords` (`word`) are
#'   added; rows for other tables are reported, since their columns cannot be
#'   filled from a harvest row.
#' * rows in the columns of one table, with `table` naming it, for example
#'   `variant`, `canonical`, `source`, `scope` for `table = "synonyms"`.
#'   Optional columns (such as `context`) may be left out.
#'
#' Checks for each row:
#'
#' * `source` is filled in (where the entry comes from);
#' * `scope` is `"global"` (or empty) or a three-letter country code;
#' * the words are filled in, and a synonym is one word for one word;
#' * the row is not in the folder already, with the same scope or as a
#'   global row (skipped as a duplicate);
#' * it does not conflict with a row that applies together with it (the same
#'   scope, or either row global), for example the same variant with another
#'   canonical word. Existing rows are never changed. Rows of two different
#'   countries do not conflict;
#' * it is not repeated in `rows`.
#'
#' Words in `variant`, `canonical`, `word` and `term` are written in lower
#' case, as the parser reads them.
#'
#' The folder of the installed package is refused. A source folder of the
#' package (`inst/extdata/lexicon`) can be used by its maintainers.
#'
#' @param dir A lexicon folder.
#' @param rows A data frame (see above).
#' @param table For rows in a table's own columns: the table, one of
#'   `"synonyms"`, `"stopwords"`, `"facet_terms"`, `"qualifier_words"`,
#'   `"descriptor_map"`, `"implied_facets"`, `"food_groups"`,
#'   `"match_codes"`. Leave `NULL` for [fm_lexicon_harvest()] output.
#' @return A data frame of class `fm_lexicon_report`, one row per input row:
#'   `table`, `entry`, `scope`, `status` (`"added"` or `"skipped"`) and
#'   `reason`. Returned invisibly; printing it shows the counts and the
#'   skipped rows.
#' @seealso [fm_lexicon_copy()], [fm_lexicon_harvest()],
#'   [fm_lexicon_evaluate()].
#' @examples
#' my_lex <- file.path(tempdir(), "my_lexicon_add")
#' unlink(my_lex, recursive = TRUE)
#' fm_lexicon_copy(my_lex)
#' new_rows <- data.frame(
#'   variant = c("bhindi", "brinjal", "lauki"),
#'   canonical = c("okra", "tomato", "bottle gourd"),
#'   source = "Example food list, 2026", scope = "IND")
#' res <- fm_lexicon_add(my_lex, new_rows, table = "synonyms")
#' res
#' "bhindi" %in% fm_lexicon(my_lex, scope = "IND")$synonyms$variant
#' @export
fm_lexicon_add <- function(dir, rows, table = NULL) {
  stopifnot(is.data.frame(rows))
  .fm_lexicon_writable(dir)
  sets <- if (is.null(table)) .fm_add_from_harvest(rows) else
    list(.fm_add_set(rows, match.arg(table, names(.fm_lexicon_keys))))
  rep <- do.call(rbind, c(list(.fm_report_empty()), lapply(sets, function(s)
    .fm_add_table(dir, s$table, s$rows, s$report))))
  rownames(rep) <- NULL
  class(rep) <- c("fm_lexicon_report", "data.frame")
  n <- table(factor(rep$status, c("added", "skipped")))
  message("fm_lexicon_add(): ", n[["added"]], " row(s) added, ",
          n[["skipped"]], " skipped.")
  invisible(rep)
}

#' Bring a project copy up to date with the shipped lexicon
#'
#' Compares a project copy with the lexicon of the installed package and
#' lists the rows the package has and the copy does not (entries added to the
#' package since the copy was made), and the rows where the two differ. With
#' `apply = TRUE` the new rows are added (with a backup, as
#' [fm_lexicon_add()]). Rows of the copy are never changed or removed: a row
#' that differs keeps the copy's value and is only reported.
#'
#' Rows found only in the copy are counted, not listed: they are your own
#' entries, or entries the package has since removed.
#'
#' A new lexicon can change matches. Before using the updated copy, compare
#' the two with [fm_lexicon_evaluate()] on a list whose matches are known.
#'
#' @param dir A project copy of the lexicon.
#' @param apply `FALSE` (default) to list the changes only; `TRUE` to add the
#'   new rows.
#' @return A data frame of class `fm_lexicon_report`, one row per new or
#'   differing row: `table`, `entry`, `scope`, `status` (`"new in package"`,
#'   `"added"` or `"differs from package"`) and `reason`. Returned invisibly;
#'   printing it shows the counts.
#' @seealso [fm_lexicon_copy()], [fm_lexicon_evaluate()].
#' @examples
#' my_lex <- file.path(tempdir(), "my_lexicon_update")
#' unlink(my_lex, recursive = TRUE)
#' fm_lexicon_copy(my_lex)
#' # as if the copy were older: one shipped synonym is missing from it
#' syn <- read.csv(file.path(my_lex, "synonyms.csv"), colClasses = "character")
#' write.csv(syn[-1, ], file.path(my_lex, "synonyms.csv"), row.names = FALSE)
#' fm_lexicon_update(my_lex)
#' fm_lexicon_update(my_lex, apply = TRUE)
#' @export
fm_lexicon_update <- function(dir, apply = FALSE) {
  if (!length(list.files(dir, pattern = "\\.csv$")))
    stop("'", dir, "' holds no lexicon tables; make a copy with ",
         "fm_lexicon_copy().", call. = FALSE)
  .fm_lexicon_writable(dir)
  diffs <- lapply(names(.fm_lexicon_keys), .fm_update_table, dir = dir,
                  apply = apply)
  rep <- do.call(rbind, c(list(.fm_report_empty()),
                          lapply(diffs, `[[`, "report")))
  class(rep) <- c("fm_lexicon_report", "data.frame")
  own <- sum(vapply(diffs, `[[`, 0L, "own"))
  message(.fm_update_message(dir, rep, own, apply))
  if (apply && any(rep$status == "added"))
    .fm_info_write(dir, list(Updated_from = paste("foodmatchr",
                                                  .fm_pkg_version()),
                             Updated_on = format(Sys.Date())))
  invisible(rep)
}

#' @export
print.fm_lexicon_report <- function(x, ...) {
  cat("<fm_lexicon_report>", nrow(x), "row(s)\n")
  if (!nrow(x)) return(invisible(x))
  tab <- table(x$table, x$status)
  for (i in rownames(tab)) {
    n <- as.vector(tab[i, ])
    k <- n > 0
    cat(sprintf("  %-16s %s\n", i,
                paste(n[k], colnames(tab)[k], collapse = ", ")))
  }
  show <- x[x$status != "added", c("table", "entry", "scope", "status",
                                    "reason")]
  if (nrow(show)) {
    cat("\n")
    print.data.frame(utils::head(show, 10), right = FALSE, row.names = FALSE)
    if (nrow(show) > 10) cat("...", nrow(show) - 10, "more rows\n")
  }
  invisible(x)
}

# ---- internal: table definitions -------------------------------------------

# per table: the columns that identify an entry (with `scope`), the columns
# that give its value, and the columns that may be left out
.fm_lexicon_keys <- list(
  synonyms = list(key = c("variant", "context"), value = "canonical",
                  optional = "context"),
  stopwords = list(key = "word", value = character(0),
                   optional = character(0)),
  facet_terms = list(key = "term",
                     value = c("facet", "value", "keep_in_identity"),
                     optional = character(0)),
  qualifier_words = list(key = "word", value = "role",
                         optional = character(0)),
  descriptor_map = list(key = "descriptor", value = c("facet", "value"),
                        optional = "note"),
  implied_facets = list(key = c("word", "group", "facet", "role"),
                        value = "value",
                        optional = c("word", "group", "value")),
  food_groups = list(key = "word", value = "group", optional = character(0)),
  match_codes = list(key = "code", value = c("label", "definition"),
                     optional = character(0)))

.fm_lower_cols <- c("variant", "canonical", "word", "term")

.fm_shipped_dir <- function() {
  system.file("extdata", "lexicon", package = "foodmatchr")
}

.fm_pkg_version <- function() as.character(utils::packageVersion("foodmatchr"))

# refuse the folder of an installed package: it is replaced at the next
# update
.fm_lexicon_writable <- function(dir) {
  d <- normalizePath(dir, winslash = "/", mustWork = FALSE)
  inst <- normalizePath(file.path(.libPaths(), "foodmatchr"),
                        winslash = "/", mustWork = FALSE)
  hit <- vapply(inst, function(p) startsWith(tolower(d), tolower(p)), TRUE)
  if (any(hit))
    stop("'", dir, "' is inside the installed package, which is replaced ",
         "at the next update. Make a project copy with fm_lexicon_copy().",
         call. = FALSE)
  invisible(TRUE)
}

# lexicon_info.txt: fields are added or replaced, others kept
.fm_info_write <- function(dir, fields) {
  f <- file.path(dir, "lexicon_info.txt")
  old <- if (file.exists(f)) as.list(read.dcf(f)[1, ]) else list()
  old[names(fields)] <- fields
  write.dcf(as.data.frame(old, stringsAsFactors = FALSE), f)
}

.fm_info_read <- function(dir, field) {
  f <- file.path(dir, "lexicon_info.txt")
  if (!file.exists(f)) return(NA_character_)
  x <- read.dcf(f)
  if (field %in% colnames(x)) x[1, field] else NA_character_
}

# a table file as text (missing file: NULL); empty cells as ""
.fm_table_read <- function(dir, table) {
  f <- file.path(dir, paste0(table, ".csv"))
  if (!file.exists(f)) return(NULL)
  x <- utils::read.csv(f, colClasses = "character", na.strings = character(0),
                       encoding = "UTF-8", check.names = FALSE)
  x[is.na(x)] <- ""
  x
}

# the comparison text of rows: identifying columns + scope, and value
.fm_row_key <- function(x, table, part = c("key", "value"), scope = TRUE) {
  part <- match.arg(part)
  cols <- .fm_lexicon_keys[[table]][[part]]
  v <- lapply(cols, function(cl) tolower(trimws(x[[cl]])))
  if (part == "key" && scope) v <- c(v, list(.fm_scope_norm(x$scope)))
  if (!length(v)) return(rep("", nrow(x)))
  do.call(paste, c(v, sep = "|"))
}

.fm_scope_norm <- function(s) {
  s <- trimws(as.character(s))
  s[is.na(s) | s == "" | tolower(s) == "global"] <- "global"
  s[s != "global"] <- toupper(s[s != "global"])
  s
}

# readable text of an entry: "bhindi -> okra"
.fm_entry_text <- function(x, table) {
  if (!nrow(x)) return(character(0))
  k <- .fm_lexicon_keys[[table]]
  side <- function(cols) {
    v <- as.data.frame(lapply(cols, function(cl) trimws(x[[cl]])))
    apply(v, 1, function(r) paste(r[r != ""], collapse = " / "))
  }
  out <- side(k$key)
  if (length(k$value)) out <- paste(out, "->", side(k$value))
  unname(out)
}

.fm_report_empty <- function() {
  data.frame(table = character(0), entry = character(0),
             scope = character(0), status = character(0),
             reason = character(0), stringsAsFactors = FALSE)
}

# ---- internal: add -----------------------------------------------------------

# rows in a table's columns: missing optional columns filled, words in lower
# case, provenance columns as text
.fm_add_set <- function(rows, table) {
  k <- .fm_lexicon_keys[[table]]
  need <- c(k$key, k$value, "source", "scope")
  miss <- need[!need %in% c(names(rows), k$optional, "scope")]
  if (length(miss))
    stop("`rows` for table '", table, "' need the column(s) ",
         toString(miss), ".", call. = FALSE)
  x <- as.data.frame(lapply(rows, as.character), stringsAsFactors = FALSE)
  for (cl in need[!need %in% names(x)]) x[[cl]] <- rep("", nrow(x))
  x[is.na(x)] <- ""
  low <- names(x) %in% .fm_lower_cols
  x[low] <- lapply(x[low], function(v) tolower(trimws(v)))
  list(table = table, rows = x, report = NULL)
}

.fm_keep_yes <- function(v) {
  tolower(trimws(ifelse(is.na(v), "", v))) %in% c("yes", "y", "keep", "true")
}

# fm_lexicon_harvest() output: kept rows by table
.fm_add_from_harvest <- function(rows) {
  need <- c("word", "canonical", "table", "keep", "source", "scope")
  miss <- need[!need %in% names(rows)]
  if (length(miss))
    stop("`rows` looks like neither fm_lexicon_harvest() output (missing: ",
         toString(miss), ") nor a table; give `table` for rows in a ",
         "table's own columns.", call. = FALSE)
  x <- rows[.fm_keep_yes(rows$keep), ]
  x$table <- trimws(ifelse(is.na(x$table), "", x$table))
  syn <- x[x$table == "synonyms", ]
  stp <- x[x$table == "stopwords", ]
  out <- list()
  if (nrow(syn)) out$syn <- .fm_add_set(data.frame(
    variant = syn$word, canonical = syn$canonical, source = syn$source,
    scope = syn$scope, stringsAsFactors = FALSE), "synonyms")
  if (nrow(stp)) out$stp <- .fm_add_set(data.frame(
    word = stp$word, source = stp$source, scope = stp$scope,
    stringsAsFactors = FALSE), "stopwords")
  c(out, .fm_harvest_other(x[!x$table %in% c("synonyms", "stopwords"), ]))
}

# kept harvest rows for other tables: reported, not added
.fm_harvest_other <- function(x) {
  if (!nrow(x)) return(list())
  rep <- data.frame(
    table = ifelse(x$table == "", "(none)", x$table),
    entry = x$word, scope = .fm_scope_norm(x$scope), status = "skipped",
    reason = ifelse(x$table == "", "no table given",
                    paste0("add rows for '", x$table, "' in the table's ",
                           "own columns, with `table`")),
    stringsAsFactors = FALSE)
  list(other = list(table = NA, rows = NULL, report = rep))
}

# reason a row is not added ("" = add it)
.fm_add_check <- function(x, old, table) {
  r <- rep("", nrow(x))
  set <- function(r, cond, msg) replace(r, r == "" & cond, msg)
  sc <- trimws(x$scope)
  r <- set(r, trimws(x$source) == "", "no source")
  r <- set(r, !(sc == "" | tolower(sc) == "global" |
                  grepl("^[A-Za-z]{3}$", sc)),
           "scope is not 'global' or a three-letter country code")
  k <- .fm_lexicon_keys[[table]]
  words <- as.data.frame(lapply(c(k$key, k$value)[!c(k$key, k$value) %in%
                                                    k$optional],
                                function(cl) trimws(x[[cl]]) == ""))
  r <- set(r, if (length(words)) apply(words, 1, any) else FALSE,
           "a required column is empty")
  if (table == "synonyms")
    r <- set(r, grepl(" ", x$variant, fixed = TRUE) |
               grepl(" ", x$canonical, fixed = TRUE),
             "a synonym is one word for one word")
  .fm_add_check_old(r, x, old, table)
}

# duplicates and conflicts, with the folder and within `rows`
.fm_add_check_old <- function(r, x, old, table) {
  set <- function(r, cond, msg) replace(r, r == "" & cond, msg)
  if (!is.null(old) && nrow(old)) r <- .fm_add_check_folder(r, x, old, table)
  # repeats among the rows that pass the checks so far
  kd <- .fm_row_key(x, table)
  kd[r != ""] <- paste0("\r", which(r != ""))
  set(r, duplicated(kd), "repeated in `rows`")
}

.fm_add_check_folder <- function(r, x, old, table) {
  o <- list(key = .fm_row_key(old, table, scope = FALSE),
            value = .fm_row_key(old, table, "value"),
            scope = .fm_scope_norm(old$scope),
            text = .fm_entry_text(old, table))
  n <- list(key = .fm_row_key(x, table, scope = FALSE),
            value = .fm_row_key(x, table, "value"),
            scope = .fm_scope_norm(x$scope))
  j <- which(r == "")
  r[j] <- vapply(j, .fm_old_reason, "", n = n, o = o)
  r
}

# one new row against the folder. A row of the same scope or a global row
# with the same value: already there. Any row that applies together with it
# (same scope, or either is global) with another value: a conflict.
.fm_old_reason <- function(j, n, o) {
  s <- n$scope[j]
  rel <- o$key == n$key[j] & (o$scope == s | o$scope == "global" |
                                s == "global")
  if (!any(rel)) return("")
  same <- which(rel & o$value == n$value[j] &
                  (o$scope == s | o$scope == "global"))
  if (length(same))
    return(if (o$scope[same[1]] == s) "already in the lexicon" else
      "already in the lexicon as a global row")
  other <- which(rel & o$value != n$value[j])
  if (!length(other)) return("")
  paste0("conflicts with the ", o$scope[other[1]], " row '",
         o$text[other[1]], "'")
}

# check and write the rows of one table; backup of the old file first
.fm_add_table <- function(dir, table, rows, report) {
  if (!is.null(report)) return(report)
  old <- .fm_table_read(dir, table)
  reason <- .fm_add_check(rows, old, table)
  ok <- reason == ""
  if (any(ok)) .fm_table_write(dir, table, old, rows[ok, , drop = FALSE])
  data.frame(table = table, entry = .fm_entry_text(rows, table),
             scope = .fm_scope_norm(rows$scope),
             status = ifelse(ok, "added", "skipped"), reason = reason,
             stringsAsFactors = FALSE)
}

.fm_table_write <- function(dir, table, old, new) {
  f <- file.path(dir, paste0(table, ".csv"))
  if (!is.null(old)) {
    bk <- file.path(dir, "backup")
    dir.create(bk, showWarnings = FALSE)
    file.copy(f, file.path(bk, paste0(table, "_",
                                      format(Sys.time(), "%Y%m%d-%H%M%S"),
                                      ".csv")))
  }
  cols <- unique(c(names(old), .fm_lexicon_keys[[table]]$key,
                   .fm_lexicon_keys[[table]]$value, "source", "scope"))
  fill <- function(d) {
    for (cl in cols[!cols %in% names(d)]) d[[cl]] <- rep("", nrow(d))
    d[, cols, drop = FALSE]
  }
  new$scope <- .fm_scope_norm(new$scope)
  out <- if (is.null(old)) fill(new) else rbind(fill(old), fill(new))
  utils::write.csv(out, f, row.names = FALSE, fileEncoding = "UTF-8",
                   na = "")
}

# ---- internal: update --------------------------------------------------------

# shipped rows missing from the copy (added with apply = TRUE) and rows
# that differ; `own` counts rows only in the copy
.fm_update_table <- function(table, dir, apply) {
  pkg <- .fm_table_read(.fm_shipped_dir(), table)
  cp <- .fm_table_read(dir, table)
  if (is.null(pkg)) return(list(report = NULL, own = 0L))
  kp <- .fm_row_key(pkg, table)
  kc <- if (is.null(cp)) character(0) else .fm_row_key(cp, table)
  i <- match(kp, kc)
  new <- is.na(i)
  differs <- rep(FALSE, length(kp))
  if (!is.null(cp))
    differs[!new] <- .fm_row_key(pkg, table, "value")[!new] !=
      .fm_row_key(cp, table, "value")[i[!new]]
  if (apply && any(new))
    .fm_table_write(dir, table, cp, pkg[new, , drop = FALSE])
  pick <- new | differs
  rep <- data.frame(
    table = rep(table, sum(pick)),
    entry = .fm_entry_text(pkg[pick, , drop = FALSE], table),
    scope = .fm_scope_norm(pkg$scope[pick]),
    status = ifelse(new[pick], if (apply) "added" else "new in package",
                    "differs from package"),
    reason = ifelse(new[pick], "", "the copy's row is kept"),
    stringsAsFactors = FALSE)
  list(report = rep, own = sum(!kc %in% kp))
}

.fm_update_message <- function(dir, rep, own, apply) {
  from <- .fm_info_read(dir, "Copied_from")
  n_new <- sum(rep$status %in% c("new in package", "added"))
  paste0("fm_lexicon_update(): copy made from ",
         if (is.na(from)) "an unknown version" else from,
         "; package now foodmatchr ", .fm_pkg_version(), ". ",
         n_new, " row(s) of the package ",
         if (apply) "added" else "not in the copy",
         "; ", sum(rep$status == "differs from package"),
         " differ (the copy's rows are kept); ", own,
         " row(s) only in the copy.",
         if (!apply && n_new) " Use `apply = TRUE` to add them." else "")
}
