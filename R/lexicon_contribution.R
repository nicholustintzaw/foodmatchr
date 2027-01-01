#' Prepare lexicon entries for sharing with the package
#'
#' Writes the text of a **"Lexicon entry"** issue for the package repository.
#' It holds the rows of a project copy (see [fm_lexicon_copy()]) that the
#' shipped lexicon does not have, and, when given, the result of
#' [fm_lexicon_evaluate()] as evidence. Paste the text into a new issue at
#' <https://github.com/nicholustintzaw/foodmatchr/issues/new/choose>. Nothing
#' is sent: the function only writes text.
#'
#' By default the text holds only the lexicon rows (food words, `source`,
#' `scope`) and counts. Food names from your own lists are added only with
#' `examples = TRUE`, because project lists may not be public: check that you
#' may share them before you do. Codes and file names are never included. The
#' name of the project copy folder is left out of the lexicon records.
#'
#' A row of the copy that differs from a shipped row (for example another
#' canonical word for the same variant) is included and marked as a change,
#' so the maintainer can see both.
#'
#' @param dir A project copy of the lexicon.
#' @param evaluation Optional result of [fm_lexicon_evaluate()], comparing the
#'   shipped lexicon (`current`) with the copy (`new`) on a list with
#'   reviewed matches. Its counts and verdict are added.
#' @param examples `FALSE` (default) to leave out food names. `TRUE` adds up
#'   to three names per row from `evaluation`: items that were gained, lost or
#'   got a new wrong candidate and whose name holds the row's word.
#' @param table Optional: only these tables (for example `"synonyms"`).
#' @param scope Optional: only rows with these scopes (for example `"IND"`
#'   or `"global"`).
#' @param file Optional path of a text file (for example
#'   `"lexicon_contribution.md"`) to write the text to.
#' @param overwrite Overwrite `file` if it exists.
#' @return The text: a character vector of lines of class
#'   `fm_lexicon_contribution`, printed as plain text. With no rows to share:
#'   a message and `character(0)`, invisibly.
#' @seealso [fm_lexicon_copy()], [fm_lexicon_add()],
#'   [fm_lexicon_evaluate()], `vignette("rounds", package = "foodmatchr")`.
#' @examples
#' my_lex <- file.path(tempdir(), "my_lexicon_contribution")
#' unlink(my_lex, recursive = TRUE)
#' fm_lexicon_copy(my_lex)
#' fm_lexicon_add(my_lex, data.frame(
#'   variant = "bhindi", canonical = "okra",
#'   source = "Example dictionary, 2026", scope = "IND"), table = "synonyms")
#' fm_lexicon_contribution(my_lex)
#' @export
fm_lexicon_contribution <- function(dir, evaluation = NULL, examples = FALSE,
                                    table = NULL, scope = NULL, file = NULL,
                                    overwrite = FALSE) {
  if (!length(list.files(dir, pattern = "\\.csv$")))
    stop("'", dir, "' holds no lexicon tables; make a copy with ",
         "fm_lexicon_copy().", call. = FALSE)
  if (!is.null(evaluation) &&
        !inherits(evaluation, "fm_lexicon_evaluation"))
    stop("`evaluation` must be the result of fm_lexicon_evaluate().",
         call. = FALSE)
  tabs <- if (is.null(table)) names(.fm_lexicon_keys) else
    match.arg(table, names(.fm_lexicon_keys), several.ok = TRUE)
  rows <- lapply(tabs, .fm_contrib_rows, dir = dir, scope = scope)
  names(rows) <- tabs
  rows <- rows[vapply(rows, nrow, 0L) > 0]
  if (!length(rows)) {
    message("fm_lexicon_contribution(): the copy has no rows that the ",
            "package lexicon does not have", if (!is.null(table) ||
                                                   !is.null(scope))
              " (for the tables and scopes chosen)", ".")
    return(invisible(character(0)))
  }
  txt <- c(.fm_contrib_head(dir, rows), .fm_contrib_rows_md(rows),
           .fm_contrib_examples(rows, evaluation, examples),
           .fm_contrib_sources(rows), .fm_contrib_check(evaluation))
  if (!is.null(file)) .fm_contrib_write(txt, file, overwrite)
  structure(txt, class = c("fm_lexicon_contribution", "character"))
}

#' @export
print.fm_lexicon_contribution <- function(x, ...) {
  cat(unclass(x), sep = "\n")
  invisible(x)
}

# ---- internal ----------------------------------------------------------------

# rows of the copy not in the package (same key, value and scope); a row with
# the key and scope of a package row but another value is marked as a change
.fm_contrib_rows <- function(table, dir, scope) {
  cp <- .fm_table_read(dir, table)
  if (is.null(cp) || !nrow(cp)) return(data.frame())
  pkg <- .fm_table_read(.fm_shipped_dir(), table)
  full <- function(x) paste(.fm_row_key(x, table),
                            .fm_row_key(x, table, "value"))
  keep <- if (is.null(pkg)) rep(TRUE, nrow(cp)) else !full(cp) %in% full(pkg)
  if (!is.null(scope))
    keep <- keep & .fm_scope_norm(cp$scope) %in% .fm_scope_norm(scope)
  x <- cp[keep, , drop = FALSE]
  k <- if (is.null(pkg)) rep(NA_integer_, nrow(x)) else
    match(.fm_row_key(x, table), .fm_row_key(pkg, table))
  x$.changes <- ifelse(is.na(k), "", .fm_entry_text(pkg, table)[k])
  rownames(x) <- NULL
  x
}

.fm_contrib_head <- function(dir, rows) {
  n <- vapply(rows, nrow, 0L)
  sc <- unique(unlist(lapply(rows, function(x) .fm_scope_norm(x$scope))))
  from <- .fm_info_read(dir, "Copied_from")
  c(paste0("<!-- Suggested title: Lexicon: ",
           toString(paste(n, names(n))), " (", toString(sc), ") -->"),
    paste0("<!-- Paste this text into a new \"Lexicon entry\" issue: ",
           "https://github.com/nicholustintzaw/foodmatchr/issues/new/choose",
           " -->"),
    "",
    paste0("Rows from a project copy of the lexicon (copy made from ",
           if (is.na(from)) "an unknown version" else from,
           "; text written with foodmatchr ", .fm_pkg_version(), " on ",
           format(Sys.Date()), ")."))
}

.fm_contrib_rows_md <- function(rows) {
  c("", "## Rows", unlist(lapply(names(rows), function(tb) {
    x <- rows[[tb]]
    csv <- x[, names(x) != ".changes", drop = FALSE]
    q <- which(vapply(csv, function(v) any(grepl("[,\"]", v)), TRUE))
    body <- utils::capture.output(utils::write.table(
      csv, sep = ",", row.names = FALSE, col.names = FALSE, na = "",
      qmethod = "double", quote = if (length(q)) unname(q) else FALSE))
    ch <- x$.changes != ""
    c("", paste0("Table: `", tb, ".csv`"), "", "```",
      paste(names(csv), collapse = ","), body, "```",
      if (any(ch)) c("", "Changes to rows of the package:", "",
                     paste0("- `", .fm_entry_text(x[ch, ], tb),
                            "` (package: `", x$.changes[ch], "`)")))
  })))
}

.fm_contrib_examples <- function(rows, evaluation, examples) {
  head <- c("", "## Example food names", "")
  if (!isTRUE(examples))
    return(c(head, paste("Not included. Food names from project lists are",
                         "added only with `examples = TRUE`.")))
  if (is.null(evaluation))
    return(c(head, "Not included: no `evaluation` was given."))
  it <- evaluation$items
  it <- it[it$status %in% c("GAINED", "LOST", "NEW WRONG CANDIDATE") &
             !is.na(it$query_name), ]
  norm <- paste0(" ", trimws(gsub("[^a-z0-9]+", " ",
                                  tolower(it$query_name))), " ")
  tab <- do.call(rbind, lapply(names(rows), function(tb) {
    x <- rows[[tb]]
    w <- tolower(trimws(x[[.fm_lexicon_keys[[tb]]$key[1]]]))
    e <- .fm_entry_text(x, tb)
    do.call(rbind, lapply(seq_along(w), function(i) {
      hit <- utils::head(which(nzchar(w[i]) & grepl(paste0(" ", w[i], " "),
                                                   norm, fixed = TRUE)), 3)
      if (!length(hit)) return(NULL)
      data.frame(row = e[i], name = it$query_name[hit],
                 status = it$status[hit], stringsAsFactors = FALSE)
    }))
  }))
  if (is.null(tab) || !nrow(tab))
    return(c(head, "No changed food name holds the words of these rows."))
  c(head, "| Row | Food name | Result |", "|---|---|---|",
    paste0("| `", tab$row, "` | ", tab$name, " | ", tab$status, " |"))
}

.fm_contrib_sources <- function(rows) {
  src <- unique(unlist(lapply(rows, function(x) trimws(x$source))))
  src <- src[nzchar(src)]
  c("", "## Source and terms", "", "Sources named in the rows:", "",
    if (length(src)) paste0("- ", src) else "- (none given)", "",
    paste("<!-- Say under which terms the words may be shared. For words",
          "known from a project's own food list: has the data owner",
          "agreed to share them? -->"))
}

.fm_contrib_check <- function(evaluation) {
  boxes <- c("",
             "- [ ] I checked the rows in a project copy.",
             "- [ ] The issue holds no personal or confidential data.")
  if (is.null(evaluation))
    return(c("", "## Check", "",
             "No evaluation given (see `fm_lexicon_evaluate()`).", boxes))
  s <- evaluation$settings
  n <- table(factor(evaluation$items$status,
                    c("GAINED", "LOST", "NEW WRONG CANDIDATE")))
  sm <- evaluation$summary
  c("", "## Check", "",
    paste0("Tested with `fm_lexicon_evaluate()` on a list with reviewed ",
           "matches (codes ", toString(s$codes), "; top ", s$k,
           " candidates):"), "",
    "| Measure | Current | New |", "|---|---|---|",
    paste0("| ", sm$measure, " | ", sm$current, " | ", sm$new, " |"), "",
    paste0("Gained ", n[["GAINED"]], ", lost ", n[["LOST"]],
           ", new wrong candidates ", n[["NEW WRONG CANDIDATE"]], "."), "",
    paste0("Verdict: ", evaluation$verdict), "",
    paste0("Lexicons: current `", .fm_contrib_id(s$current), "`; new `",
           .fm_contrib_id(s$new), "`."), boxes)
}

# lexicon record without the name of the project copy folder
.fm_contrib_id <- function(id) {
  if (is.null(id) || is.na(id)) return("unknown")
  sub("^project copy: [^|]*\\|", "project copy |", id)
}

.fm_contrib_write <- function(txt, file, overwrite) {
  if (file.exists(file) && !overwrite)
    stop("'", file, "' exists; use `overwrite = TRUE` to replace it.",
         call. = FALSE)
  con <- file(file, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(txt, con)
  message("Wrote '", file, "'.")
}
