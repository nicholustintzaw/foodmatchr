#' Run facets, matching and the review export in one call
#'
#' Builds facets for both lists with the same lexicon, runs [fm_match()],
#' writes the standard result files and the round-1 review workbook. The
#' candidate file gets extra columns from `query_trace` (after `query_name`)
#' and `ref_trace` (after `ref_name`), so each candidate can be traced back to
#' its source rows without a merge.
#'
#' Files written in `out_dir`:
#' * `results/step1_facets_<labels[1]>.csv`,
#'   `results/step1_facets_<labels[2]>.csv`
#' * `results/step2_candidates.rds` (the [fm_match()] object)
#' * `results/step2_candidates.csv` (candidates + trace columns)
#' * `results/step2_no_identity_match.csv` (query rows with no candidate +
#'   query trace columns)
#' * `review/<workbook>` (by [fm_review_export()], round 1), if `workbook` is
#'   given.
#'
#' @param query,ref Data frames: the list to be matched and the reference list.
#' @param query_code,query_name,ref_code,ref_name Code and name columns.
#' @param out_dir Output folder (sub-folders `results/` and `review/` are made).
#' @param workbook File name of the review workbook, or `NULL` for none.
#' @param labels Two words for the facet file names and the facet `source`
#'   (query, reference).
#' @param query_info,ref_info Optional data frames for the workbook (column
#'   `code` + extra columns), passed to [fm_review_export()].
#' @param query_trace,ref_trace Optional data frames (column `code` + extra
#'   columns) added to the candidate file.
#' @param lexicon A lexicon from [fm_lexicon()].
#' @param review_args Optional list of further arguments for
#'   [fm_review_export()], for example `list(ref_list = ..., drop = ...,
#'   candidate_flag = ..., col_order = ..., list_labels = ...,
#'   column_notes = ...)`.
#'   Without `list_labels`, the workbook names the lists from `labels`
#'   (e.g. "query list (diet)").
#' @param ... Matching settings passed to [fm_match()] (`identity_min` is
#'   required; for example `form_min`, `other_min`, `k`, `weights`, `sort`,
#'   `identity_band`, `drop_conflict`).
#' @return The [fm_match()] object, invisibly.
#' @examples
#' ex <- function(f) read.csv(system.file("extdata", "examples", f,
#'                                        package = "foodmatchr"),
#'                            colClasses = "character")
#' out <- file.path(tempdir(), "fm_run_example")
#' m <- fm_run_match(ex("example_diet.csv"), ex("example_reference.csv"),
#'                   query_code = "code", query_name = "name_en",
#'                   ref_code = "code", ref_name = "name_en", out_dir = out,
#'                   workbook = if (requireNamespace("openxlsx",
#'                                                   quietly = TRUE))
#'                     "review_round1.xlsx",
#'                   identity_min = 0.3, k = 3)
#' list.files(out, recursive = TRUE)
#' @export
fm_run_match <- function(query, ref, query_code, query_name, ref_code,
                         ref_name, out_dir,
                         workbook = NULL, labels = c("query", "ref"),
                         query_info = NULL, ref_info = NULL,
                         query_trace = NULL, ref_trace = NULL,
                         lexicon = fm_lexicon(), review_args = list(), ...) {
  for (dd in c("results", "review")) dir.create(file.path(out_dir, dd),
                                                showWarnings = FALSE,
                                                recursive = TRUE)
  wr <- function(x, f) utils::write.csv(x, file.path(out_dir, "results", f),
                                        row.names = FALSE,
                                        fileEncoding = "UTF-8", na = "")

  # 1. facets: the same parser and lexicon on both lists
  fq <- fm_facets(query, code = query_code, name = query_name,
                  lexicon = lexicon, source = labels[1])
  fr <- fm_facets(ref, code = ref_code, name = ref_name, lexicon = lexicon,
                  source = labels[2])
  wr(fq, paste0("step1_facets_", labels[1], ".csv"))
  wr(fr, paste0("step1_facets_", labels[2], ".csv"))

  # 2. hierarchical matching
  t0 <- Sys.time()
  m <- fm_match(fq, fr, lexicon = lexicon, ...)
  cat(nrow(query), " ", labels[1], " rows vs ", nrow(ref), " ", labels[2],
      " rows, run time ",
      round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), " sec\n",
      sep = "")
  print(m)
  saveRDS(m, file.path(out_dir, "results", "step2_candidates.rds"))

  # 3. candidates with trace columns
  pick <- function(tr, key) {
    if (is.null(tr)) return(NULL)
    stopifnot("code" %in% names(tr))
    tr[match(key, as.character(tr$code)), setdiff(names(tr), "code"),
       drop = FALSE]
  }
  ca <- m$candidates
  front <- c("query_code", "query_name", "ref_code", "ref_name")
  parts <- list(ca[, c("query_code", "query_name")],
                pick(query_trace, ca$query_code),
                ca[, c("ref_code", "ref_name")], pick(ref_trace, ca$ref_code),
                ca[, setdiff(names(ca), front)])
  ca <- do.call(cbind, parts[!vapply(parts, is.null, TRUE)])
  rownames(ca) <- NULL
  wr(ca, "step2_candidates.csv")
  ni <- m$no_identity_match
  if (!is.null(query_trace)) ni <- cbind(ni, pick(query_trace, ni$code))
  rownames(ni) <- NULL
  wr(ni, "step2_no_identity_match.csv")

  # 4. review workbook (round 1)
  if (!is.null(workbook)) {
    # plain-word labels of the two lists for the workbook, from `labels`
    # unless given
    if (is.null(review_args$list_labels) &&
        !identical(labels, c("query", "ref")))
      review_args$list_labels <- c(
        query = paste0("query list (", labels[1], ")"),
        reference = paste0("reference list (", labels[2], ")"))
    do.call(fm_review_export,
            c(list(m, file.path(out_dir, "review", workbook),
                   query_info = query_info,
                   ref_info = ref_info, round = 1, overwrite = TRUE),
              review_args))
  }
  invisible(m)
}
