# MS&E 226 Project Part 2 -- Section 3(a) and 3(b): logistic regression for inference.
# The model is defined in code/inference_functions.R (chosen on development data only).
#
# 3(a), development data only:
#   Rscript code/08_inference.R
# 3(b), also fit the same model on the holdout (one team member, no AI tool open on the holdout):
#   Rscript code/08_inference.R /path/to/house2022_holdout.csv
# Only coefficient tables are printed and saved, never individual holdout rows.

source("code/inference_functions.R")
options(width = 200)

ALPHA <- 0.05
args <- commandArgs(trailingOnly = TRUE)
pres_median <- dev_pres_median()

show <- function(tab) print(tab[, .(label, estimate = round(estimate, 3), se = round(se, 3),
                                    p = signif(p, 3), ci_low = round(ci_low, 3), ci_high = round(ci_high, 3),
                                    odds_ratio = round(odds_ratio, 2), significant)])

# ---- 3(a): development data -------------------------------------------------------------------
dev <- build_inference_data(fread("data/dime_transformed.csv", showProgress = FALSE), pres_median)
fd <- fit_inference(dev, ALPHA)
cat(sprintf("Development: %d candidates, %d winners; glm warnings: %d\n", fd$n, fd$wins, fd$warnings))
show(fd$table)
dir.create("results", showWarnings = FALSE)
fwrite(cbind(sample = "development", n = fd$n, fd$table), "results/inference_dev.csv")

# ---- 3(b): holdout -----------------------------------------------------------------------------
if (length(args) == 1) {
  path <- path.expand(args[1])
  if (!identical(unname(tools::md5sum(path)), readLines("data/split/holdout_md5.txt")[1]))
    stop("Holdout checksum does not match data/split/holdout_md5.txt")
  ho <- build_inference_data(fread(path, showProgress = FALSE), pres_median)
  fh <- fit_inference(ho, ALPHA)
  cat(sprintf("\nHoldout: %d candidates, %d winners; glm warnings: %d\n", fh$n, fh$wins, fh$warnings))
  show(fh$table)
  fwrite(cbind(sample = "holdout", n = fh$n, fh$table), "results/inference_holdout.csv")

  # Side-by-side comparison. diff_z compares the two estimates using both standard errors
  # (the samples are independent); |diff_z| > 1.96 means they differ more than chance suggests.
  a <- fd$table; b <- fh$table
  cmp <- data.table(label = a$label,
                    dev_estimate = a$estimate, dev_ci_low = a$ci_low, dev_ci_high = a$ci_high, dev_p = a$p,
                    holdout_estimate = b$estimate, holdout_ci_low = b$ci_low, holdout_ci_high = b$ci_high,
                    holdout_p = b$p,
                    same_sign = sign(a$estimate) == sign(b$estimate),
                    dev_significant = a$significant, holdout_significant = b$significant,
                    holdout_ci_width_ratio = (b$ci_high - b$ci_low) / (a$ci_high - a$ci_low),
                    holdout_est_in_dev_ci = b$estimate >= a$ci_low & b$estimate <= a$ci_high,
                    diff_z = (b$estimate - a$estimate) / sqrt(a$se^2 + b$se^2))
  num <- names(cmp)[sapply(cmp, is.double)]
  cmp[, (num) := lapply(.SD, signif, 3), .SDcols = num]
  fwrite(cmp, "results/inference_comparison.csv")
  cat("\nDevelopment vs holdout:\n"); print(cmp)
}
cat("\nDone.\n")
