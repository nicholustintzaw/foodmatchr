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
  q_val <- strsplit(as.character(ifelse(q_na, "", query)), "|", fixed = TRUE)
  r_val <- strsplit(as.character(ifelse(r_na, "", reference)), "|", fixed = TRUE)
  overlap <- vapply(seq_along(q_val), function(i) {
    length(intersect(q_val[[i]], r_val[[i]])) > 0
  }, logical(1))
  # later assignments take precedence over earlier ones
  out <- rep("conflict", length(query))
  out[overlap] <- "match"
  out[r_na] <- "ref_not_stated"
  out[q_na] <- "query_not_stated"
  out[q_na & r_na] <- "both_not_stated"
  out
}
