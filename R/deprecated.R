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
#' @name foodmatchr-deprecated
#' @keywords internal
NULL

#' @rdname foodmatchr-deprecated
#' @export
fm_score <- function(...) {
  .Deprecated("fm_rerank", package = "foodmatchr")
  fm_rerank(...)
}
