# =============================================================================
# data-raw/vignette_figures.R : the figures of vignette("foodmatchr")
#
# Draws the five figures of the "Get started" vignette into vignettes/figures/
# (PNG). No project data: the facet figure is the live output of fm_facets()
# on an example name. Run from the package root after changing the workflow,
# the function list or the parser, then rebuild the vignette:
#   Rscript data-raw/vignette_figures.R
# OUTPUT  vignettes/figures/
#         pkg_fig1_workflow.png      steps and functions
#         pkg_fig2_facets.png        one name split into facets
#         pkg_fig3_hierarchy.png     the matching hierarchy
#         pkg_fig4_review_loop.png   export -> review -> QC -> next round /
#                                    consolidate
#         pkg_fig5_architecture.png  package, lexicon, Stata twins,
#                                    user scripts
# =============================================================================
library(grid) # nolint: library_require_linter. standalone script
suppressPackageStartupMessages(
  library(foodmatchr) # nolint: library_require_linter. standalone script
)
fig_dir <- file.path("vignettes", "figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

# ---- drawing helpers (base R grid on a 0-100 canvas) -------------------------
pal <- list(
  prep  = c(fill = "#eef3f8", line = "#2c7fb8"),
  scope = c(fill = "#e6f2f2", line = "#2a9d8f"),
  match = c(fill = "#e8f4ea", line = "#31a354"),
  rev   = c(fill = "#f3eef8", line = "#756bb1"),
  lex   = c(fill = "#fff8e6", line = "#d9a400"),
  warn  = c(fill = "#fdf0e8", line = "#d95f0e"),
  data  = c(fill = "#ffffff", line = "#888888"),
  grey  = c(fill = "#f2f2f2", line = "#aaaaaa"),
  final = c(fill = "#2c7fb8", line = "#2c7fb8"))
# box centred at (x, y); lines = character vector, the first line bold
box <- function(x, y, w, h, lines, p = pal$prep, size = 11, dash = FALSE,
                txt = "black", r = 0.12) {
  grid.roundrect(unit(x, "native"), unit(y, "native"),
                 unit(w, "native"), unit(h, "native"),
                 r = unit(r, "snpc"),
                 gp = gpar(fill = p[["fill"]], col = p[["line"]], lwd = 1.6,
                           lty = if (dash) 2 else 1))
  n <- length(lines); step <- min(3.1 * size / 11, h / (n + 0.9))
  ys <- y + (seq(n, 1) - (n + 1) / 2) * step
  for (i in seq_len(n))
    grid.text(lines[i], unit(x, "native"), unit(ys[i], "native"),
              gp = gpar(fontsize = if (i == 1) size + 1 else size - 0.5,
                        fontface = if (i == 1) "bold" else "plain",
                        col = if (i == 1) txt else
                          if (txt == "white") "white" else "#333333"))
}
# arrow along the points (x, y)
arr <- function(x, y, col = "#555555", lty = 1, lwd = 1.5) {
  grid.lines(unit(x, "native"), unit(y, "native"),
             arrow = arrow(length = unit(2.6, "mm"), type = "closed"),
             gp = gpar(col = col, fill = col, lty = lty, lwd = lwd))
}
note <- function(x, y, label, col = "#555555", size = 10, just = "centre",
                 face = "italic")
  grid.text(label, unit(x, "native"), unit(y, "native"), just = just,
            gp = gpar(fontsize = size, col = col, fontface = face))

save_fig <- function(name, width, height, draw) {
  vp <- viewport(xscale = c(0, 100), yscale = c(0, 100))
  png(file.path(fig_dir, paste0(name, ".png")), width = width,
      height = height, units = "in", res = 150)
  grid.newpage(); pushViewport(vp); draw(); dev.off()
  invisible(file.path(fig_dir, paste0(name, ".png")))
}

# ---- Figure 1: steps and functions -------------------------------------------
save_fig("pkg_fig1_workflow", 11, 10.5, function() {
  box(24, 94.5, 36, 7, c("Query list", "items that need a code / value"),
      pal$data)
  box(76, 94.5, 36, 7, c("Reference list", "items that carry the value"),
      pal$data)
  box(50, 82.3, 86, 9.6,
      c("Step 0 · Prepare and check each list (your script)",
        paste0("code as text · English name · local name · flags   →   ",
               "fm_check_input()"),
        paste0("helpers: fm_name_key() · fm_namesim() · fm_nearest() · ",
               "fm_flag_share() · fm_write_csv()"),
        paste0("QC workbooks: fm_qc_check() · fm_write_qc()   ·   ",
               "stable ids: fm_registry_ids()")), pal$prep)
  arr(c(24, 24), c(91, 87.5)); arr(c(76, 76), c(91, 87.5))
  box(50, 70.5, 86, 7.5,
      c("Step 1 · Matching unit and scope (your script)",
        paste0("one row per item, or per item × ingredient with a trace id",
               " · blocks · rows left out or flagged")),
      pal$scope)
  arr(c(50, 50), c(77.5, 74.4))
  box(30, 57.5, 46, 8, c("Step 2 · Facets: fm_facets()",
                         "same parser and lexicon on both lists",
                         "identity · form · other facets"), pal$prep)
  box(80, 57.5, 26, 8, c("Lexicon: fm_lexicon()", "editable CSV tables"),
      pal$lex, size = 10, dash = TRUE)
  arr(c(66.8, 53.2), c(57.5, 57.5), col = "#d9a400")
  arr(c(30, 30), c(66.7, 61.7))
  box(30, 44.5, 46, 8, c("Step 3 · Match: fm_match()",
                         "identity gate → form → other",
                         "top-k candidates · fm_rerank() re-sorts"), pal$match)
  arr(c(30, 30), c(53.4, 48.7))
  box(80, 44.5, 26, 7, c("no_identity_match", "manual search or rule"),
      pal$warn, size = 10)
  arr(c(53.2, 66.8), c(44.5, 44.5), col = "#d95f0e")
  box(30, 31.5, 46, 7, c("Step 4 · Review workbook", "fm_review_export()"),
      pal$rev)
  arr(c(30, 30), c(40.4, 35.2))
  box(80, 31.5, 26, 7, c("Reviewers (Excel)", "select · code · comment"),
      pal$data, size = 10)
  arr(c(53.2, 66.8), c(31.5, 31.5))
  box(30, 18.5, 46, 7, c("Step 5 · Review QC, after every round",
                         "fm_review_qc() · fix until no stop-level rows"),
      pal$rev)
  arr(c(80, 80, 53.2), c(27.8, 18.5, 18.5))
  grid.lines(unit(c(6.8, 4, 4, 6.8), "native"),
             unit(c(18.5, 18.5, 31.5, 31.5), "native"),
             arrow = arrow(length = unit(2.6, "mm"), type = "closed"),
             gp = gpar(col = "#756bb1", fill = "#756bb1", lwd = 1.8))
  note(5, 25, "open rows:", col = "#756bb1", size = 9.5, just = "left")
  note(5, 23, "next round", col = "#756bb1", size = 9.5, just = "left")
  box(30, 6, 46, 6, "Step 6 · Consolidate: fm_review_consolidate()", pal$rev,
      size = 10.5)
  arr(c(30, 30), c(14.9, 9.1))
  box(77, 6, 38, 6, "Step 7 · Link the values (your script)", pal$final,
      txt = "white", size = 10.5)
  arr(c(53.2, 57.8), c(6, 6))
  grid.lines(unit(c(54.5, 56, 56, 54.5), "native"),
             unit(c(61.5, 61.5, 28, 28), "native"),
             gp = gpar(col = "#31a354", lwd = 2))
  note(56.5, 64.2, "fm_run_match(): steps 2-4 in one call", col = "#1d6b35",
       size = 10, just = "left", face = "bold")
})

# ---- Figure 2: one name split into facets ------------------------------------
nm <- "Beef meat, lean, ca. 5% fat, boiled* (without salt), drained"
f2 <- fm_facets(nm)
fc <- c("identity", "cooking", "preservation", "physical", "processing",
        "part", "maturity", "fat", "additive")
vals <- vapply(fc, function(v) {
  x <- f2[[v]][1]; if (is.na(x)) "—" else x
}, "")
save_fig("pkg_fig2_facets", 11, 5.6, function() {
  box(50, 90, 70, 9, c("Name in the list", nm), pal$data, size = 11)
  box(50, 72, 70, 8,
      c("fm_clean() + lexicon",
        paste0("lower case · tags ('*', brackets) · synonyms · stop words",
               " · facet terms")),
      pal$lex, size = 10, dash = TRUE)
  arr(c(50, 50), c(85.4, 76.2))
  grp <- c(identity = "identity", cooking = "form", preservation = "form",
           physical = "form", processing = "form",
           part = "other", maturity = "other", fat = "other",
           additive = "other")
  col <- list(identity = pal$match, form = pal$prep, other = pal$rev)
  xs <- seq(7, 93, length.out = length(fc))
  for (i in seq_along(fc)) {
    p <- col[[grp[[fc[i]]]]]
    if (vals[i] == "—") p <- pal$grey
    box(xs[i], 40, 10.2, 13, c(fc[i], vals[i]), p, size = 9)
    arr(c(50, xs[i]), c(67.8, 47))
  }
  note(7, 25, "IDENTITY", col = "#1d6b35", size = 10, face = "bold")
  note(mean(xs[2:5]), 25,
       "FORM: cooking · preservation · physical · processing",
       col = "#1f5f8b", size = 10, face = "bold")
  note(mean(xs[6:9]), 25, "OTHER: part · maturity · fat · additive",
       col = "#5b4d99", size = 10, face = "bold")
  note(50, 10,
       paste0("Grey = not stated. 'Not stated' is kept apart from ",
              "'different' when two names are compared."),
       size = 10.5, col = "#333333", face = "plain")
})

# ---- Figure 3: matching hierarchy --------------------------------------------
save_fig("pkg_fig3_hierarchy", 11, 6.5, function() {
  trap <- function(y, wt, wb, lines, p, size = 11) {
    h <- 12
    grid.polygon(unit(c(40 - wt / 2, 40 + wt / 2, 40 + wb / 2, 40 - wb / 2),
                      "native"),
                 unit(c(y + h / 2, y + h / 2, y - h / 2, y - h / 2), "native"),
                 gp = gpar(fill = p[["fill"]], col = p[["line"]], lwd = 1.6))
    for (i in seq_along(lines))
      grid.text(lines[i], unit(40, "native"),
                unit(y + 2.6 - (i - 1) * 4.2, "native"),
                gp = gpar(fontsize = if (i == 1) size + 1 else size - 1,
                          fontface = if (i == 1) "bold" else "plain"))
  }
  trap(90, 70, 62, c("All reference rows in scope",
                     "(the block the query row belongs to)"), pal$prep)
  trap(76, 62, 54, c("Candidate pool",
                     "shares ≥ 1 identity word (after synonyms)"), pal$prep)
  trap(62, 54, 46, c("(a) IDENTITY · gate",
                     "identity_score ≥ identity_min (set by the user)"),
       pal$match)
  trap(48, 46, 38, c("(b) FORM · rank and flag",
                     "optional form_min, drop_conflict"), pal$match)
  trap(34, 38, 30, c("(c) OTHER · rank and flag", "optional other_min"),
       pal$match)
  box(40, 17, 26, 9, c("Top-k candidates", "per query row, sorted"),
      pal$final, txt = "white")
  arr(c(40, 40), c(27.8, 21.7))
  box(84, 76, 26, 11, c("String fallback", "no shared word: compare",
                        "identity by spelling (typos)"), pal$data, size = 10)
  grid.lines(unit(c(70.8, 67.2), "native"), unit(c(76, 76), "native"),
             gp = gpar(col = "#888888", lty = 2))
  box(84, 58, 26, 11, c("no_identity_match", "manual search, proxy rule",
                        "or 'unmatched'"), pal$warn, size = 10)
  arr(c(63.2, 70.8), c(60, 58), col = "#d95f0e")
  box(84, 38, 26, 11, c("Not stated ≠ different", "a generic reference item",
                        "stays in, with a form gap"), pal$data, size = 10)
  grid.lines(unit(c(70.8, 59.2), "native"), unit(c(40, 46), "native"),
             gp = gpar(col = "#888888", lty = 2))
})

# ---- Figure 4: review loop ---------------------------------------------------
save_fig("pkg_fig4_review_loop", 11, 5.4, function() {
  box(14, 78, 22, 18, c("Candidates", "fm_match() object", "(round r)"),
      pal$match, size = 10.5)
  box(40, 78, 22, 18, c("Workbook", "fm_review_export()",
                        "candidates + 1 manual row", "reference list sheet"),
      pal$rev, size = 10.5)
  box(66, 78, 22, 18, c("Reviewers", "select_final · match_code",
                        "comment · expert · final_note"),
      pal$data, size = 10.5)
  box(90, 78, 18, 18, c("Review QC", "fm_review_qc()", "after every round",
                        "stop · review · info"), pal$rev, size = 10.5)
  arr(c(25.2, 28.8), c(78, 78)); arr(c(51.2, 54.8), c(78, 78))
  arr(c(77.2, 80.8), c(78, 78))
  box(78, 22, 34, 16, c("Decision log (CSV)",
                        "fm_review_consolidate(): all rounds",
                        "round · reviewer · date"), pal$lex, size = 10.5)
  arr(c(90, 90), c(68.8, 30.2))
  box(30, 22, 34, 16, c("Final decisions", "latest per query row",
                        "n_ref_items > 1: team decision"),
      pal$final, txt = "white", size = 10.5)
  arr(c(60.8, 47.2), c(22, 22))
  grid.lines(unit(c(84, 84, 40, 40), "native"),
             unit(c(68.8, 48, 48, 68.8), "native"),
             arrow = arrow(length = unit(2.6, "mm"), type = "closed"),
             gp = gpar(col = "#756bb1", fill = "#756bb1", lwd = 1.6, lty = 2))
  note(42, 52,
       paste0("queries still open: round r + 1 ",
              "(fm_review_export(decision_log =))"),
       col = "#756bb1", size = 10, just = "left")
  note(91.2, 42, "nothing open:", size = 9.5, col = "#555555", just = "left")
  note(91.2, 38.5, "step 6", size = 9.5, col = "#555555", just = "left")
  note(30, 6, "→ step 7: link values", size = 10, col = "#1f5f8b",
       face = "bold")
})

# ---- Figure 5: architecture --------------------------------------------------
save_fig("pkg_fig5_architecture", 11, 6, function() {
  box(50, 86, 86, 13,
      c("Your workflow scripts (one per application)",
        paste0("read and prepare the two lists · choose matching unit, ",
               "scope and settings"),
        "call the package · link values afterwards"), pal$scope)
  box(25, 51, 40, 25,
      c("foodmatchr (R package)",
        "engine: fm_clean · fm_facets · fm_compare_facets",
        "fm_match · fm_rerank · fm_run_match",
        "review: fm_review_export · fm_review_qc · fm_review_import",
        "fm_review_consolidate · fm_current_decisions · fm_match_codes",
        "QC: fm_qc_check · fm_write_qc · fm_registry_ids",
        "helpers: fm_check_input · fm_name_key · fm_namesim",
        "fm_nearest · fm_flag_share · fm_format_num · fm_write_csv"),
      pal$match, size = 10)
  box(75, 51, 40, 25, c("Stata twins (optional)",
                        "fm_check_input_dta · fm_name_key · fm_nearest",
                        "fm_flag_share · fm_export_csv · namesim",
                        "fm_qc_add · fm_export_qc · fm_registry_ids",
                        "for the preparation steps (0-1)",
                        "same rules, same output files"), pal$prep, size = 10)
  arr(c(25, 25), c(79.3, 62.7)); arr(c(75, 75), c(79.3, 62.7))
  grid.lines(unit(c(45.6, 54.4), "native"), unit(c(51, 51), "native"),
             arrow = arrow(ends = "both", length = unit(2.4, "mm"),
                           type = "closed"),
             gp = gpar(col = "#555555", fill = "#555555", lwd = 1.5))
  box(25, 15, 40, 12, c("Lexicon (inst/extdata/lexicon)",
                        "facet terms · synonyms · stop words · qualifiers",
                        "descriptor map · implied facets · match codes"),
      pal$lex, size = 10, dash = TRUE)
  arr(c(25, 25), c(21.2, 39.3), col = "#d9a400")
  arr(c(40, 60), c(39.3, 21.2))
  box(75, 15, 40, 12, c("Outputs (always written by code)",
                        "facet files · candidates · no-identity list",
                        "review workbook · decision log"), pal$data, size = 10)
})
