#' Compare facet values between a query item and a reference item
#'
#' Facet comparison has **five states**, not two, because a facet that is
#' not stated is different from a facet that conflicts. This matters here:
#' most reference (Intake / EI) names are commodity-level and state no
#' cooking method at all.
#'
#' | state | meaning | example (query -> reference) |
#' |---|---|---|
#' | `match` | same value | boiled -> boiled |
#' | `conflict` | different values | raw -> fried |
#' | `ref_not_stated` | query states it, reference is generic | boiled -> (none): a form gap |
#' | `query_not_stated` | reference is more specific than query | (none) -> fried |
#' | `both_not_stated` | neither states it | |
#'
#' @param query,reference Character vectors of facet values (as produced by
#'   [fm_facets()]; `"|"` separates multiple values, `NA` = not stated).
#' @return Character vector of states, the same length as `query`.
#' @export
#' @examples
#' fm_compare_facets(c("boiled", "raw", "boiled", NA, NA),
#'                   c("boiled", "fried", NA, "fried", NA))
fm_compare_facets <- function(query, reference) {
  stopifnot(length(query) == length(reference))
  q_na <- is.na(query) | query == ""
  r_na <- is.na(reference) | reference == ""
  overlap <- mapply(function(a, b) {
    length(intersect(strsplit(a, "|", fixed = TRUE)[[1]],
                     strsplit(b, "|", fixed = TRUE)[[1]])) > 0
  }, ifelse(q_na, "", query), ifelse(r_na, "", reference), USE.NAMES = FALSE)
  out <- ifelse(q_na & r_na, "both_not_stated",
         ifelse(q_na, "query_not_stated",
         ifelse(r_na, "ref_not_stated",
         ifelse(overlap, "match", "conflict"))))
  unname(out)
}
