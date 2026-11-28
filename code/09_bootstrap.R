# MS&E 226 Project Part 2 -- Section 3(c): bootstrap confidence intervals (development data only).
# Uses the same fixed specification as 3(a) (code/inference_functions.R).
#   Rscript code/09_bootstrap.R        (or source("code/09_bootstrap.R") from the project root)
# Resamples the 1,793 Democratic and Republican development candidates with replacement, refits
# the logistic regression each time, and takes the 2.5th and 97.5th percentiles of each coefficient.
# The development median used to fill missing district vote share stays fixed (same specification).
#
# Outputs (results/):
#   inference_bootstrap.csv              Standard vs bootstrap comparison, one row per coefficient
#   inference_bootstrap_diagnostics.csv  numbers used to explain why the intervals differ
#   fig_bootstrap_table.png              the comparison table as an image
#   fig_bootstrap_diagnostics.png        the diagnostics table as an image
#   fig_bootstrap_forest.png             Standard vs bootstrap intervals, side by side
# The figures need the ggplot2 and gridExtra packages; if they are missing, the figures are skipped.

source("code/inference_functions.R")
options(width = 200)

B <- 2000
set.seed(226)

pres_median <- dev_pres_median()
dev <- build_inference_data(fread("data/dime_transformed.csv", showProgress = FALSE), pres_median)
n <- nrow(dev)

fd <- fit_inference(dev)               # standard regression output , as in 3(a)
terms <- fd$table$term

fit_coefs <- function(d) {
  fit <- suppressWarnings(glm(INFERENCE_FORMULA, data = d, family = binomial))
  coef(fit)[terms]
}

# ---- Bootstrap ---------------------------------------------------------------------------------
boot <- t(replicate(B, fit_coefs(dev[sample.int(n, n, replace = TRUE)])))
cat(sprintf("Bootstrap replicates: %d; replicates with NA coefficients: %d\n", B, sum(!complete.cases(boot))))

q <- apply(boot, 2, quantile, probs = c(0.025, 0.975), na.rm = TRUE)
cmp <- data.table(
  label = fd$table$label,
  estimate = fd$table$estimate,
  std_se = fd$table$se, boot_se = apply(boot, 2, sd, na.rm = TRUE),
  std_low = fd$table$ci_low, std_high = fd$table$ci_high,
  boot_low = q[1, ], boot_high = q[2, ])
cmp[, `:=`(width_ratio = (boot_high - boot_low) / (std_high - std_low),
           std_sig = std_low > 0 | std_high < 0,
           boot_sig = boot_low > 0 | boot_high < 0,
           odds_ratio = exp(estimate), boot_or_low = exp(boot_low), boot_or_high = exp(boot_high))]

cmp_out <- copy(cmp)
num <- names(cmp_out)[sapply(cmp_out, is.double)]
cmp_out[, (num) := lapply(.SD, signif, 3), .SDcols = num]
print(cmp_out)
dir.create("results", showWarnings = FALSE)
fwrite(cmp_out, "results/inference_bootstrap.csv")

# ---- Diagnostics: why do the intervals differ? ----------------------------------------------
# log2_pac == 0 means no PAC money (negative totals were set to 0 when the variable was built).
zero_pac   <- dev$log2_pac == 0
challenger <- dev$incumbent == 0 & dev$open_seat == 0
diag <- data.table(
  quantity = c("Correlation of log2 receipts and log2 PAC",
               "Share of candidates with zero PAC money",
               "Share of challengers with zero PAC money",
               "Winners among zero-PAC candidates",
               "Correlation of bootstrap estimates (receipts, PAC)"),
  value = c(cor(dev$log2_receipts, dev$log2_pac),
            mean(zero_pac),
            mean(zero_pac[challenger]),
            sum(dev$won[zero_pac]),
            cor(boot[, "log2_receipts"], boot[, "log2_pac"], use = "complete.obs")))
diag[, value := signif(value, 3)]
cat("\nDiagnostics:\n"); print(diag)
fwrite(diag, "results/inference_bootstrap_diagnostics.csv")

# ---- Figures --------------------------------------------------------------------------------
if (requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("gridExtra", quietly = TRUE)) {
  library(ggplot2); library(gridExtra); library(grid)

  # Table image. Rounded text version of cmp; odds ratios are for the coefficient scale in the report.
  f2 <- function(x) formatC(x, format = "f", digits = 2)
  ci <- function(lo, hi) sprintf("(%s, %s)", f2(lo), f2(hi))
  cmp_fig <- cmp[label != "Intercept"]   # intercept stays in the CSV but is not interpretable in a figure
  tab <- cmp_fig[, .(Coefficient = label,
                 `Estimate (log-odds)` = f2(estimate),
                 `Standard regression 95% CI` = ci(std_low, std_high),
                 `Bootstrap 95% CI` = ci(boot_low, boot_high),
                 `Width ratio` = f2(width_ratio),
                 `Significant (standard)` = ifelse(std_sig, "Yes", "No"),
                 `Significant (bootstrap)` = ifelse(boot_sig, "Yes", "No"),
                 `Odds ratio (bootstrap 95% CI)` = sprintf("%s %s", f2(odds_ratio), ci(boot_or_low, boot_or_high)))]
  # Highlight rows where the two methods disagree on significance, or the bootstrap CI is >1.5x wider.
  flag <- which(cmp_fig$std_sig != cmp_fig$boot_sig | cmp_fig$width_ratio > 1.5)
  fills <- matrix("white", nrow(tab), ncol(tab)); fills[flag, ] <- "#fdebd0"
  theme_t <- ttheme_minimal(
    core = list(bg_params = list(fill = fills, col = "grey85"), fg_params = list(cex = 0.8, hjust = 0, x = 0.03)),
    colhead = list(bg_params = list(fill = "grey90", col = "grey85"), fg_params = list(cex = 0.8, fontface = "bold")))
  g <- tableGrob(as.data.frame(tab), rows = NULL, theme = theme_t)
  png("results/fig_bootstrap_table.png", width = 13.5, height = 3.3, units = "in", res = 200)
  grid.newpage()
  grid.draw(arrangeGrob(g, top = textGrob("Standard regression vs bootstrap 95% confidence intervals, development data (2,000 resamples)",
                                           gp = gpar(fontface = "bold", cex = 1)),
                        bottom = textGrob("Shaded rows: bootstrap CI at least 1.5x wider, or significance differs between methods.",
                                          gp = gpar(cex = 0.7, col = "grey30"), x = 0.01, hjust = 0)))
  dev.off()

  # Diagnostics table image.
  dtab <- copy(diag); dtab[, value := ifelse(quantity == "Winners among zero-PAC candidates",
                                              as.character(value), formatC(value, format = "f", digits = 2))]
  setnames(dtab, c("Diagnostic", "Value"))
  png("results/fig_bootstrap_diagnostics.png", width = 7, height = 2.2, units = "in", res = 200)
  grid.newpage()
  grid.draw(tableGrob(as.data.frame(dtab), rows = NULL,
    theme = ttheme_minimal(core = list(fg_params = list(cex = 0.85, hjust = 0, x = 0.03), bg_params = list(col = "grey85")),
                           colhead = list(fg_params = list(cex = 0.85, fontface = "bold"),
                                          bg_params = list(fill = "grey90", col = "grey85")))))
  dev.off()

  # Forest plot: each coefficient on its own scale (log-odds), intercept omitted.
  fp <- cmp[label != "Intercept"]
  long <- rbind(fp[, .(label, method = "Standard regression", estimate, low = std_low, high = std_high)],
                fp[, .(label, method = "Bootstrap", estimate, low = boot_low, high = boot_high)])
  long[, label := factor(label, levels = fp$label)]
  p <- ggplot(long, aes(y = method, x = estimate, xmin = low, xmax = high, colour = method)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
    geom_pointrange(size = 0.45) +
    facet_wrap(~ label, scales = "free_x", ncol = 3, labeller = label_wrap_gen(28)) +
    scale_colour_manual(values = c("Standard regression" = "#1f77b4", "Bootstrap" = "#d62728")) +
    labs(x = "Coefficient (log-odds), 95% CI", y = NULL, colour = NULL,
         title = "Standard vs bootstrap confidence intervals (development data)") +
    theme_minimal(base_size = 10) + theme(legend.position = "bottom", strip.text = element_text(face = "bold"))
  ggsave("results/fig_bootstrap_forest.png", p, width = 10, height = 6, dpi = 200, bg = "white")
  cat("\nSaved figures to results/\n")
} else {
  message("ggplot2 and/or gridExtra not installed: skipping figures. Run install.packages(c('ggplot2','gridExtra')).")
}
cat("\nDone.\n")
