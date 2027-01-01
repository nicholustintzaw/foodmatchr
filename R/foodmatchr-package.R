#' foodmatchr: facet-based food-item matching with managed manual review
#'
#' foodmatchr helps match food items recorded in dietary intake data (the
#' *query* side) to items in a reference database, such as an environmental
#' impact (EI) or food composition database (the *reference* side).
#'
#' The package does **not** try to make final matching decisions
#' automatically. Manual and expert review, often over several rounds, stays
#' part of the workflow. The package does four things:
#'
#' 1. Breaks food names on **both** sides into the same facets
#'    ([fm_facets()]), with food knowledge kept in editable lexicon tables
#'    ([fm_lexicon()]).
#' 2. Proposes ranked candidates in a fixed hierarchy (identity, then
#'    cooking / preservation / physical form, then other facets), with
#'    user-defined cut-offs ([fm_match()]).
#' 3. Manages review rounds through review workbooks, a QC check of each
#'    reviewed workbook and a decision log ([fm_review_export()],
#'    [fm_review_qc()], [fm_review_consolidate()]).
#' 4. Lets the lexicon learn from reviewed decisions between rounds or
#'    countries ([fm_lexicon_harvest()], [fm_lexicon_evaluate()],
#'    [fm_lexicon_add()]).
#'
#' @section Workflow:
#' \preformatted{
#' 0. Prepare input   code, English and local name    fm_check_input()
#'                    quality checks with their rows  fm_qc_check()
#' 1. Matching unit   what one query row is; scope    (user script)
#' 2. Facets          same parser on both lists       fm_facets()
#'                    lexicon tables                  fm_lexicon()
#' 3. Match           (a) identity gate               fm_match()
#'                    (b) cooking / preservation /
#'                        physical form
#'                    (c) other facets; ranks         fm_rerank()
#'    Steps 2-4 in one call                           fm_run_match()
#' 4. Review          workbook: select, code          fm_review_export()
#' 5. Review QC       after every round               fm_review_qc()
#'    Next round      open queries only               fm_review_import()
#' 6. Consolidate     all rounds -> decisions         fm_review_consolidate()
#' Between rounds     harvest lexicon entries         fm_lexicon_harvest()
#'                    test on another list            fm_lexicon_evaluate()
#'                    add to a project copy           fm_lexicon_add()
#' }
#'
#' @section Articles:
#' * `vignette("foodmatchr")`: concept and workflow (Get started).
#' * `vignette("lexicon")`: developing the lexicon.
#' * `vignette("rounds")`: improving matching round by round, sharing entries
#'   and getting lexicon updates.
#' * `vignette("design")`: the design record.
#'
#' @keywords internal
"_PACKAGE"
