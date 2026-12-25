# print() methods for the main results. Each result keeps its structure (a
# data frame or a list, accessed with `$` as before); the class only adds a
# short summary when the object is printed. Use unclass() or str() to see
# the full object.

#' @export
print.fm_input_check <- function(x, ...) {
  cat("<fm_input_check>", nrow(x), "issue(s)\n")
  if (nrow(x)) {
    tab <- table(x$check)
    for (i in names(tab)) cat(sprintf("  %-24s %d row(s)\n", i, tab[[i]]))
    cat("\n")
    print.data.frame(utils::head(x, 10), right = FALSE, row.names = FALSE)
    if (nrow(x) > 10) cat("...", nrow(x) - 10, "more rows\n")
  }
  invisible(x)
}

#' @export
print.fm_review_qc <- function(x, ...) {
  lv <- vapply(x$checks, `[[`, character(1), "level")
  nm <- vapply(x$checks, `[[`, character(1), "name")
  nr <- vapply(x$checks, function(k) nrow(k$data), numeric(1))
  cat("<fm_review_qc>\n")
  cat("  groups            : ", nrow(x$status), " (",
      sum(x$status$answered), " answered)\n", sep = "")
  cat("  selected rows     :", nrow(x$selected), "\n")
  cat("  stop-level rows   :", x$n_stop, "\n")
  for (l in c("stop", "review")) {
    k <- lv == l & nr > 0
    if (any(k))
      cat(sprintf("  %-18s: %s\n", paste(l, "checks"),
                  paste0(nm[k], " (", nr[k], ")", collapse = ", ")))
  }
  cat("  next              :", if (x$n_stop > 0)
    "fix the stop-level rows in the workbook and run QC again" else
      "no stop-level rows; open queries go to the next round", "\n")
  invisible(x)
}

#' @export
print.fm_review_import <- function(x, ...) {
  s <- x$summary
  cat("<fm_review_import>\n")
  cat("  imported          :", s[["imported"]], "\n")
  cat("  open              :", s[["open"]], "(return in the next export)\n")
  cat("  with errors       :", s[["error"]], "\n")
  cat("  decision log rows :", nrow(x$log), "\n")
  err <- x$report[x$report$status == "error", c("query_code", "reason")]
  if (nrow(err)) {
    cat("\n")
    print.data.frame(utils::head(err, 10), right = FALSE, row.names = FALSE)
    if (nrow(err) > 10) cat("...", nrow(err) - 10, "more items with errors\n")
  }
  invisible(x)
}

#' @export
print.fm_review_consolidate <- function(x, ...) {
  d <- x$decisions
  cat("<fm_review_consolidate>\n")
  cat("  queries decided   :", length(unique(d$query_code)), "\n")
  cat("  decision rows     : ", nrow(d), " (", sum(d$n_ref_items > 1),
      " in queries with several reference items)\n", sep = "")
  cat("  groups answered   :", sum(x$status$answered), "of",
      nrow(x$status), "\n")
  cat("  rounds            :", length(unique(x$report$source_file)), "\n")
  if (nrow(d)) {
    tab <- table(d$match_code, useNA = "ifany")
    cat("  match codes       :",
        paste0(names(tab), " (", tab, ")", collapse = ", "), "\n")
  }
  invisible(x)
}
