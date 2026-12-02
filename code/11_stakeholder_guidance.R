# MS&E 226 Project Part 2 -- Section 4: numbers used in the stakeholder guidance.
# Development data only; uses the same fixed specification as Section 3 (code/inference_functions.R).
#   Rscript code/11_stakeholder_guidance.R
#
# 1. Combined money association: doubling total receipts AND PAC contributions together
#    (sum of the two coefficients). PAC money is part of total receipts, so this is the
#    realistic "twice as much money" comparison. Standard (regression output) and bootstrap
#    95% intervals; the bootstrap repeats 09_bootstrap.R (2,000 resamples, seed 226).
# 2. What an odds ratio means in win probability, for a few starting probabilities.
# 3. Fundraising and outcomes by primary result, non-incumbents (selection discussion, 4(c)).
#
# Output: results/stakeholder_guidance.csv

source("code/inference_functions.R")
options(width = 200)

pres_median <- dev_pres_median()
raw <- fread("data/dime_transformed.csv", showProgress = FALSE)
dev <- build_inference_data(raw, pres_median)
fd  <- fit_inference(dev)
b <- coef(fd$fit); V <- vcov(fd$fit)

# ---- 1. Combined money association ---------------------------------------------------------
a <- setNames(rep(0, length(b)), names(b)); a[c("log2_receipts", "log2_pac")] <- 1
est <- sum(a * b); se <- sqrt(drop(t(a) %*% V %*% a))

set.seed(226); B <- 2000; n <- nrow(dev)
boot_sum <- replicate(B, {
  fit <- suppressWarnings(glm(INFERENCE_FORMULA, data = dev[sample.int(n, n, replace = TRUE)],
                              family = binomial))
  sum(coef(fit)[c("log2_receipts", "log2_pac")])
})
bq <- quantile(boot_sum, c(0.025, 0.975))
money <- data.table(
  quantity = c("Combined doubling: log-odds", "Combined doubling: odds ratio"),
  estimate = c(est, exp(est)),
  std_low  = c(est - 1.96 * se, exp(est - 1.96 * se)),
  std_high = c(est + 1.96 * se, exp(est + 1.96 * se)),
  boot_low = c(bq[1], exp(bq[1])), boot_high = c(bq[2], exp(bq[2])))
cat("Doubling receipts and PAC money together:\n"); print(money[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 3) else x)])

# ---- 2. Odds ratios as win probabilities ---------------------------------------------------
shift <- function(p, or) or * p / (1 - p) / (1 + or * p / (1 - p))
ors <- c(money_doubling = exp(est), district_plus10 = exp(b[["aligned_10pt"]]))
probs <- CJ(start = c(0.05, 0.25, 0.50), change = names(ors))
probs[, new := shift(start, ors[change])]
cat("\nStarting win probability -> probability after the change (other predictors fixed):\n")
print(probs[, .(change, start, new = round(new, 3))])

# ---- 3. Non-incumbents by primary result ---------------------------------------------------
ni <- raw[party %in% c(100, 200) & ico.status != "I"]
ni[, primary := fifelse(is.na(pwinner) | pwinner == "", "no primary result", fifelse(pwinner == "W", "won primary", "lost primary"))]
prim <- ni[, .(candidates = .N, general_winners = sum(won),
               median_receipts = median(total.receipts), median_pac = median(total.pac.contribs)),
           by = primary][order(primary)]
cat("\nNon-incumbents by primary result:\n"); print(prim)

# ---- Save ----------------------------------------------------------------------------------
dir.create("results", showWarnings = FALSE)
out <- rbind(
  money[, .(section = "combined_money", item = quantity, value = estimate, low_std = std_low,
            high_std = std_high, low_boot = boot_low, high_boot = boot_high)],
  probs[, .(section = "odds_to_probability", item = paste(change, "from", start), value = new,
            low_std = NA, high_std = NA, low_boot = NA, high_boot = NA)],
  prim[, .(section = "primary_result", item = paste(primary, "candidates/winners/median receipts"),
           value = median_receipts, low_std = candidates, high_std = general_winners,
           low_boot = median_pac, high_boot = NA)], fill = TRUE)
fwrite(out, "results/stakeholder_guidance.csv")
cat("\nSaved results/stakeholder_guidance.csv\n")
