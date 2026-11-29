# Section 3(d): multiple hypothesis testing on the development-data results from 3(a).
# Uses the same fixed specification as 3(a) (code/inference_functions.R).
#   Rscript code/10_multiple_testing.R   (or source("code/10_multiple_testing.R") from the project root)
# Family of tests: the 9 predictor coefficients. The intercept is not a hypothesis about any predictor,
# so it is excluded (a sensitivity check below includes it). Adjusts the regression-output p-values with
#   - Bonferroni: p * m, capped at 1 (controls the chance of ANY false positive)
#   - Benjamini-Hochberg (BH): controls the expected share of false positives among the coefficients called
#     significant (false discovery rate)
# and compares significance at the 0.05 level before and after adjustment.
#
# Outputs (results/):
#   inference_multiple_testing.csv   raw and adjusted p-values and significance, one row per coefficient
#   fig_multiple_testing_table.png   the same table as an image

source("code/inference_functions.R")
options(width = 200)

ALPHA <- 0.05
pres_median <- dev_pres_median()
dev <- build_inference_data(fread("data/dime_transformed.csv", showProgress = FALSE), pres_median)
fd <- fit_inference(dev, ALPHA)

tab <- fd$table[term != "(Intercept)"]
m <- nrow(tab)
tab[, `:=`(p_bonferroni = p.adjust(p, method = "bonferroni"),
           p_bh         = p.adjust(p, method = "BH"))]
tab[, `:=`(sig_raw = p < ALPHA, sig_bonferroni = p_bonferroni < ALPHA, sig_bh = p_bh < ALPHA)]

cat(sprintf("Family size m = %d; Bonferroni per-test threshold = 0.05/%d = %.5f\n", m, m, ALPHA / m))
res <- tab[order(p), .(label, estimate, p, p_bonferroni, p_bh, sig_raw, sig_bonferroni, sig_bh)]
out <- copy(res); num <- names(out)[sapply(out, is.double)]
out[, (num) := lapply(.SD, signif, 3), .SDcols = num]
print(out)
dir.create("results", showWarnings = FALSE)
fwrite(out, "results/inference_multiple_testing.csv")

cat(sprintf("\nSignificant at 0.05: unadjusted %d, Bonferroni %d, BH %d\n",
            sum(tab$sig_raw), sum(tab$sig_bonferroni), sum(tab$sig_bh)))
cat("Dropped by Bonferroni:", paste(tab[sig_raw & !sig_bonferroni, label], collapse = "; "), "\n")
cat("Dropped by BH:        ", paste(tab[sig_raw & !sig_bh, label], collapse = "; "), "\n")

# Sensitivity: include the intercept in the family (m = 10)
p10 <- fd$table$p
s10 <- data.table(label = fd$table$label, p_bonf10 = p.adjust(p10, "bonferroni"), p_bh10 = p.adjust(p10, "BH"))
cat("\nSensitivity, intercept included (m = 10):\n")
print(s10[label != "Intercept", .(label, p_bonf10 = signif(p_bonf10, 3), p_bh10 = signif(p_bh10, 3),
                                  sig_bonf10 = p_bonf10 < ALPHA, sig_bh10 = p_bh10 < ALPHA)])

# ---- Figure ----------------------------------------------------------------------------------
if (requireNamespace("gridExtra", quietly = TRUE)) {
  library(gridExtra); library(grid)
  pf <- function(x) ifelse(x < 0.001, "<0.001", formatC(x, format = "f", digits = 3))
  yn <- function(x) ifelse(x, "Yes", "No")
  ft <- res[, .(Coefficient = label,
                `Estimate (log-odds)` = formatC(estimate, format = "f", digits = 2),
                `p-value` = pf(p),
                `Bonferroni-adjusted p` = pf(p_bonferroni),
                `BH-adjusted p` = pf(p_bh),
                `Significant, unadjusted` = yn(sig_raw),
                `Significant, Bonferroni` = yn(sig_bonferroni),
                `Significant, BH` = yn(sig_bh))]
  # Shade rows where the decision changes under either correction.
  flag <- which(res$sig_raw != res$sig_bonferroni | res$sig_raw != res$sig_bh)
  fills <- matrix("white", nrow(ft), ncol(ft)); fills[flag, ] <- "#fdebd0"
  theme_t <- ttheme_minimal(
    core = list(bg_params = list(fill = fills, col = "grey85"), fg_params = list(cex = 0.8, hjust = 0, x = 0.03)),
    colhead = list(bg_params = list(fill = "grey90", col = "grey85"), fg_params = list(cex = 0.8, fontface = "bold")))
  g <- tableGrob(as.data.frame(ft), rows = NULL, theme = theme_t)
  ttl <- textGrob(sprintf("Multiple-testing adjustments, development data (m = %d coefficients, 0.05 level)", m),
                  gp = gpar(fontface = "bold", cex = 1))
  note <- textGrob("Shaded rows: significance at the 0.05 level changes under Bonferroni or BH. Intercept excluded.",
                   gp = gpar(cex = 0.7, col = "grey30"), x = 0.01, hjust = 0)
  # Size the image from the table's own width on this machine so margins are even on any OS.
  png(tempfile(fileext = ".png"), width = 30, height = 8, units = "in", res = 100)
  w <- max(convertWidth(sum(g$widths), "in", valueOnly = TRUE),
           convertWidth(grobWidth(ttl), "in", valueOnly = TRUE),
           convertWidth(grobWidth(note), "in", valueOnly = TRUE))
  h <- convertHeight(sum(g$heights), "in", valueOnly = TRUE)
  dev.off()
  png("results/fig_multiple_testing_table.png", width = w + 1, height = h + 1, units = "in", res = 200)
  grid.newpage()
  grid.draw(arrangeGrob(g, top = ttl, bottom = note))
  dev.off()
  cat("\nSaved figure to results/\n")
} else {
  message("gridExtra not installed: skipping figure. Run install.packages('gridExtra').")
}
cat("\nDone.\n")
