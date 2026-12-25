#' foodmatchr: facet-based food-item matching with managed manual review
#'
#' foodmatchr helps match food items recorded in dietary intake data (the
#' *query* side) to items in a reference database, such as an environmental
#' impact (EI) or food composition database (the *reference* side).
#'
#' The package does **not** try to make final matching decisions
#' automatically. Manual and expert review, often over several rounds, stays
#' part of the workflow. The package does three things:
#'
#' 1. Breaks food names on **both** sides into the same facets
#'    ([fm_facets()]).
#' 2. Proposes ranked candidates in a fixed hierarchy (identity, then
#'    cooking / preservation / physical form, then other facets), with
#'    user-defined cut-offs ([fm_match()]).
#' 3. Manages review rounds through export and import of review workbooks and
#'    a decision log ([fm_review_export()], [fm_review_import()]).
#'
#' @section Workflow:
#' \preformatted{
#' 0. Prepare input   English name + separate local name     fm_check_input()
#' 1. Facets          same parser on query AND reference     fm_facets()
#' 2. Match           (a) identity gate                      fm_match()
#'                    (b) cooking / preservation / physical
#'                    (c) other facets
#' 3. Score and rank  component scores, sorted               fm_rerank()
#' 4. Review          export -> comment, select, code ->     fm_review_export()
#'                    import -> decision log (repeatable)    fm_review_import()
#' }
#'
#' @keywords internal
"_PACKAGE"
