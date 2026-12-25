#' Deprecated functions
#'
#' These functions still work but give a warning. They will be removed in a
#' later version.
#'
#' * `fm_score()`: use [fm_rerank()]. Renamed because genieclust exports a
#'   function of the same name (#7).
#'
#' @param ... Passed to the new function.
#' @return The result of the new function.
#' @examples
#' m <- fm_match(fm_facets("Egg, hen, boiled"),
#'               fm_facets(c("Egg, boiled", "Egg, fried")), identity_min = 0.3)
#' # the old name gives a deprecation warning (shown here as text)
#' tryCatch(fm_score(m$candidates), warning = conditionMessage)
#' # and the same result as the new name
#' old <- suppressWarnings(fm_score(m$candidates))
#' identical(old, fm_rerank(m$candidates))
#' @name foodmatchr-deprecated
#' @keywords internal
NULL

#' @rdname foodmatchr-deprecated
#' @export
fm_score <- function(...) {
  .Deprecated("fm_rerank", package = "foodmatchr")
  fm_rerank(...)
}
