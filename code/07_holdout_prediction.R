# MS&E 226 Project Part 2 -- Section 2: prediction on the holdout set.
# Applies the pipelines saved in Part 1 (results/final_pipeline.rds and the full-cycle benchmark),
# unchanged, to the holdout once, and reports the same metrics as Part 1 Section 6.
#
# Run from the project folder by one team member, with no AI tool open on the holdout folder:
#   Rscript code/07_holdout_prediction.R /path/to/house2022_holdout.csv
# It checks the holdout against data/split/holdout_md5.txt first, and prints and saves only
# summary metrics, never individual holdout rows.

source("code/pipeline_functions.R")

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) stop("Usage: Rscript code/07_holdout_prediction.R /path/to/house2022_holdout.csv")
HOLDOUT_PATH <- path.expand(args[1])

# ---- Confirm the holdout is the file saved in Part 1 ------------------------------------------
expected_md5 <- readLines("data/split/holdout_md5.txt")[1]
actual_md5 <- unname(tools::md5sum(HOLDOUT_PATH))
if (!identical(actual_md5, expected_md5)) stop("Holdout checksum does not match data/split/holdout_md5.txt")
cat("Holdout checksum matches:", actual_md5, "\n")

ho  <- fread(HOLDOUT_PATH, showProgress = FALSE)
dev <- fread("data/dime_transformed.csv", showProgress = FALSE)
y <- ho$won
inc <- ho$ico.status == "I"
cat("Holdout rows:", nrow(ho), " winners:", sum(y), sprintf("(%.1f%%)", 100 * mean(y)), "\n")

# Data-quality counts only (the holdout is evaluated as saved; nothing is removed).
name_key <- paste(tolower(trimws(ho$lname)), tolower(trimws(ho$fname)), ho$state)
cat("Holdout districts with more than one recorded winner:",
    sum(ho[won == 1, .N, by = district]$N > 1), "\n")
cat("Holdout records sharing a last name, first name and state with another holdout record:",
    sum(duplicated(name_key) | duplicated(name_key, fromLast = TRUE)), "\n")

# ---- Predictions -------------------------------------------------------------------------------
final <- readRDS("results/final_pipeline.rds")
bench <- readRDS("results/full_cycle_benchmark_pipeline.rds")

# The two Part 1 references, refit on all development data exactly as in Section 6.
dev_rate <- mean(dev$won)
inc_rates <- tapply(dev$won, dev$ico.status, mean)
p_inc <- inc_rates[as.character(ho$ico.status)]
p_inc <- cap(ifelse(is.na(p_inc), dev_rate, p_inc))

preds <- list(
  baseline   = cap(rep(dev_rate, nrow(ho))),
  incumbency = as.numeric(p_inc),
  final      = predict_pipeline(final, ho),
  benchmark  = predict_pipeline(bench, ho))
labels <- c(baseline = "baseline (development win rate)", incumbency = "incumbency only",
            final = paste0("FINAL: ", final$algorithm, " (Set ", final$feature_set, ")"),
            benchmark = paste0("benchmark: ", bench$algorithm, " (Set ", bench$feature_set, ")"))

# ---- Metrics (same definitions as Part 1) ------------------------------------------------------
obs_loss <- function(y, p) { p <- cap(p); -(y * log(p) + (1 - y) * log(1 - p)) }
se <- function(x) sd(x) / sqrt(length(x))
ref_loss <- obs_loss(y, preds$incumbency)

metrics <- rbindlist(lapply(names(preds), function(m) {
  p <- preds[[m]]; l <- obs_loss(y, p)
  data.table(model = labels[[m]],
             log_loss = mean(l), se_log_loss = se(l),
             d_vs_incumbency = mean(l - ref_loss), se_d = se(l - ref_loss),   # paired, same rows
             auc = auc(y, p),
             ni_log_loss = log_loss(y[!inc], p[!inc]), ni_auc = auc(y[!inc], p[!inc]),
             TP = sum(p > THRESHOLD & y == 1), FP = sum(p > THRESHOLD & y == 0),
             FN = sum(p <= THRESHOLD & y == 1), TN = sum(p <= THRESHOLD & y == 0))
}))
metrics[, `:=`(TPR = TP / (TP + FN), FPR = FP / (FP + TN), precision = TP / pmax(TP + FP, 1),
               cost_per_cand = (FP + 2 * FN) / (TP + FP + FN + TN))]

# Part 1 cross-validation results for the same models (selection folds, seed 226).
cv <- fread("results/results_prediction.csv")[folds == "random_226"]
cv_rows <- rbind(cv[alg == "baseline"], cv[alg == "incumbency"],
                 cv[alg == final$algorithm & set == final$feature_set],
                 cv[alg == bench$algorithm & set == bench$feature_set])
cv_rows <- cv_rows[, .(model = labels, log_loss, se_log_loss, d_vs_incumbency, se_d, auc,
                       ni_log_loss, ni_auc, TP, FP, FN, TN, TPR, FPR, precision, cost_per_cand)]

out <- rbind(cbind(sample = "holdout", metrics), cbind(sample = "Part 1 CV (development)", cv_rows))
num <- names(out)[sapply(out, is.double)]
out[, (num) := lapply(.SD, round, 4), .SDcols = num]
fwrite(out, "results/holdout_prediction.csv")

# Calibration of the final pipeline on the holdout (same bins as Part 1).
CAL_BINS <- c(0, 0.05, 0.10, 0.20, 1/3, 0.50, 0.75, 1)
cal <- data.table(p = preds$final, y = y)[, .(n = .N, mean_predicted = round(mean(p), 3),
                                               observed_win_rate = round(mean(y), 3)),
                                           by = .(bin = cut(p, CAL_BINS, include.lowest = TRUE))][order(bin)]
fwrite(cal, "results/holdout_calibration.csv")

options(width = 200)
cat("\nHoldout vs Part 1 cross-validation (threshold for the confusion matrix: 1/3):\n")
print(out[, .(sample, model, log_loss, se_log_loss, d_vs_incumbency, se_d, auc, ni_log_loss, ni_auc,
              TP, FP, FN, TN, TPR, FPR, precision, cost_per_cand)])
cat("\nCalibration of the final pipeline on the holdout:\n"); print(cal)
cat("\nWrote results/holdout_prediction.csv and results/holdout_calibration.csv\n")
