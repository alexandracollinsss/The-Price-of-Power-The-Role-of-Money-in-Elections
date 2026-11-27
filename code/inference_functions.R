# MS&E 226 Project Part 2 -- Section 3: the inference model, shared by 08_inference.R and any
# later Section 3 scripts (bootstrap, multiple testing).
#
# The specification below was chosen using the development data only, before the holdout was
# opened, and is kept fixed for every sample it is fitted to.
#
# Model: logistic regression of won (1 = won the 2022 general election) on
#   incumbent, open_seat      vs. challenger (baseline)
#   republican                vs. Democrat
#   female                    vs. male or gender not coded
#   aligned_10pt              own party's 2020 presidential vote share in the district, per 10 points
#   log2_receipts             total receipts, per doubling (log base 2 of 1 + dollars)
#   log2_pac                  PAC contributions, per doubling
#   log2_self                 contributions from the candidate, per doubling
#   ideology_extremity        absolute value of the recipient CFscore
#
# Choices, and why:
#   - Democrats and Republicans only (1,793 of 1,839 development candidates). The 46 others won
#     2 seats, too few to estimate a separate effect, and the stakeholder backs major-party
#     candidates. Keeping them would risk a coefficient that cannot be estimated in the smaller
#     holdout sample.
#   - State is left out: 56 levels for about 1,800 candidates would give many unstable
#     coefficients, and district presidential vote already captures most state-level partisanship.
#   - Gender code U (63 development candidates, none of whom won) is grouped with male, because
#     a separate U indicator cannot be estimated when no U candidate wins.
#   - Money is logged because it is highly skewed (as in Part 1); base 2 makes each coefficient
#     the change in log-odds for a doubling. Negative totals (refunds) are set to 0.
#   - Missing district presidential vote share (1% of development candidates) is filled with
#     the development median, as in Part 1 Section 5(e). The same development median is used for
#     every sample so the specification is identical.

library(data.table)

INFERENCE_FORMULA <- won ~ incumbent + open_seat + republican + female + aligned_10pt +
  log2_receipts + log2_pac + log2_self + ideology_extremity

TERM_LABELS <- c(
  "(Intercept)"      = "Intercept",
  incumbent          = "Incumbent (vs. challenger)",
  open_seat          = "Open-seat candidate (vs. challenger)",
  republican         = "Republican (vs. Democrat)",
  female             = "Female",
  aligned_10pt       = "Own-party presidential vote share (+10 points)",
  log2_receipts      = "Total receipts (doubling)",
  log2_pac           = "PAC contributions (doubling)",
  log2_self          = "Self-funding (doubling)",
  ideology_extremity = "Ideological extremity (|CFscore|)")

# Development median of district presidential vote share, used to fill missing values.
dev_pres_median <- function() {
  dev <- fread("data/dime_transformed.csv", showProgress = FALSE)
  median(dev$district.pres.vs, na.rm = TRUE)
}

build_inference_data <- function(raw, pres_median) {
  d <- as.data.table(copy(raw))[party %in% c(100, 200)]
  pres <- fifelse(is.na(d$district.pres.vs), pres_median, d$district.pres.vs)
  lg2 <- function(x) log2(1 + pmax(as.numeric(x), 0))
  d[, .(won,
        incumbent  = as.integer(ico.status == "I"),
        open_seat  = as.integer(ico.status == "O"),
        republican = as.integer(party == 200),
        female     = as.integer(cand.gender == "F"),
        aligned_10pt = 10 * fifelse(party == 100, pres, 1 - pres),
        log2_receipts = lg2(total.receipts),
        log2_pac   = lg2(total.pac.contribs),
        log2_self  = lg2(total.contribs.from.candidate),
        ideology_extremity = abs(recipient.cfscore))]
}

# Fits the model and returns the standard regression output with Wald 95% intervals
# (estimate +/- 1.96 standard errors), on the log-odds and odds-ratio scales.
fit_inference <- function(d, alpha = 0.05) {
  n_warn <- 0
  fit <- withCallingHandlers(glm(INFERENCE_FORMULA, data = d, family = binomial),
    warning = function(w) { n_warn <<- n_warn + 1; invokeRestart("muffleWarning") })
  s <- summary(fit)$coefficients
  z_crit <- qnorm(1 - alpha / 2)   # 1.96 for alpha = 0.05
  tab <- data.table(term = rownames(s), label = TERM_LABELS[rownames(s)],
                    estimate = s[, 1], se = s[, 2], z = s[, 3], p = s[, 4])
  tab[, `:=`(ci_low = estimate - z_crit * se, ci_high = estimate + z_crit * se)]
  tab[, `:=`(odds_ratio = exp(estimate), or_low = exp(ci_low), or_high = exp(ci_high),
             significant = p < alpha)]
  list(fit = fit, table = tab, n = nrow(d), wins = sum(d$won), warnings = n_warn)
}
