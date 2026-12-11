library(data.table)
library(xgboost)
source("00 Load Data.R")
analysis <- get_clean("analysis", "analysis_data.rds", copy = FALSE)
set.seed(2026)

# Exposure, outcome, confounders
X <- "D"
Y <- "Y"
Z <- setdiff(names(analysis), c(X, Y, "jid"))

x <- analysis[[X]]
y <- analysis[[Y]]
z <-analysis[, ..Z]

# Propensity scores are clipped to [TRIM, 1 - TRIM]
TRIM <- 0.01
clip01 <- function(p, eps = TRIM) pmin(pmax(p, eps), 1 - eps)

report_estimate <- function(est, ci, digits = 1) {
  f <- function(v) sprintf(paste0("%.", digits, "f%%"), 100 * unname(v))
  cat(f(est), " [ ", f(ci[1]), " , ", f(ci[2]), " ]\n", sep = "")
}

# Naive difference in means
TV <- mean(y[x==1]) - mean(y[x==0])
TV

# IPW

cv_xgb <- function(df, y, weights = NULL, ...) {
  
  dtrain <- xgb.DMatrix(data = as.matrix(df), label = y, weight = weights)
  params <- list(objective = "binary:logistic", eval_metric = "logloss")
  
  cv <- xgb.cv(
    params = params,
    data = dtrain,
    nrounds = 1000,
    nfold = 5,
    early_stopping_rounds = 10,
    verbose = FALSE,
    ...
  )
  
  best_iteration <- cv$best_iteration
  if (is.null(best_iteration)) best_iteration <- cv$early_stop$best_iteration
  if (is.null(best_iteration)) best_iteration <- cv$niter
  
  mod <- xgb.train(
    params = params,
    data = dtrain,
    nrounds = best_iteration,
    verbose = FALSE,
    ...
  )
  
  mod
}

pred_xgb <- function(mod, df_test, do_x = NULL, X = "X") {
  if (!is.null(do_x)) df_test[[X]] <- do_x
  predict(mod, as.matrix(df_test))
}

xgb_x_z <- cv_xgb(z, x)
pi <- clip01(pred_xgb(xgb_x_z, z))

ATE_ipw <- mean(x * y / pi - (1 - x) * y / (1 - pi))

ATE_ipw_boot <- c()
for (b in seq_len(500)) {
  b_idx <- sample.int(length(y), replace = TRUE)
  ATE_ipw_boot <- c(
    ATE_ipw_boot,
    mean(x[b_idx] * y[b_idx] / pi[b_idx] - (1 - x[b_idx]) * y[b_idx] / (1 - pi[b_idx]))
  )
}

ci_ipw <- c(
  2 * ATE_ipw - quantile(ATE_ipw_boot, prob = 0.975),
  2 * ATE_ipw - quantile(ATE_ipw_boot, prob = 0.025)
)

report_estimate(ATE_ipw, ci_ipw)

# Outcome regression
xgb_y_xz <- cv_xgb(data.table(x = x, z), y)
mu1 <- pred_xgb(xgb_y_xz, data.table(x = x, z), do_x = 1, X = "x")
mu0 <- pred_xgb(xgb_y_xz, data.table(x = x, z), do_x = 0, X = "x")

ATE_xgb <- mean(mu1 - mu0)

ATE_xgb_boot <- c()
for (b in seq_len(500)) {
  b_idx <- sample.int(length(mu1), replace = TRUE)
  ATE_xgb_boot <- c(ATE_xgb_boot, mean(mu1[b_idx] - mu0[b_idx]))
}

ci_xgb <- c(
  2 * ATE_xgb - quantile(ATE_xgb_boot, prob = 0.975),
  2 * ATE_xgb - quantile(ATE_xgb_boot, prob = 0.025)
)

report_estimate(ATE_xgb, ci_xgb)

# Logistic GLM (month as a factor, not a linear trend)
glm_terms <- Z
if ("month" %in% Z) glm_terms[glm_terms == "month"] <- "factor(month)"
fit <- glm(reformulate(c(X, glm_terms), response = Y), data = analysis, family = binomial())

p1 <- predict(fit, newdata = copy(analysis)[, (X) := 1], type = "response")
p0 <- predict(fit, newdata = copy(analysis)[, (X) := 0], type = "response")

ATE_glm <- mean(p1 - p0)

ATE_glm_boot <- c()
for (b in seq_len(500)) {
  b_idx <- sample.int(nrow(analysis), replace = TRUE)
  ATE_glm_boot <- c(ATE_glm_boot, mean(p1[b_idx] - p0[b_idx]))
}

ci_glm <- c(
  2 * ATE_glm - quantile(ATE_glm_boot, prob = 0.975),
  2 * ATE_glm - quantile(ATE_glm_boot, prob = 0.025)
)

report_estimate(ATE_glm, ci_glm)

# AIPW, reusing the IPW and outcome regression fits
ATE_aipw <- mean(x * (y - mu1) / pi + mu1 - ((1 - x) * (y - mu0) / (1 - pi) + mu0))

ATE_aipw_boot <- c()
for (b in seq_len(500)) {
  b_idx <- sample.int(length(y), replace = TRUE)
  ATE_aipw_boot <- c(
    ATE_aipw_boot,
    mean(
      (mu1[b_idx] - mu0[b_idx]) +
        x[b_idx] * (y[b_idx] - mu1[b_idx]) / pi[b_idx] -
        (1 - x[b_idx]) * (y[b_idx] - mu0[b_idx]) / (1 - pi[b_idx])
    )
  )
}

ci_aipw <- c(
  2 * ATE_aipw - quantile(ATE_aipw_boot, prob = 0.975),
  2 * ATE_aipw - quantile(ATE_aipw_boot, prob = 0.025)
)

report_estimate(ATE_aipw, ci_aipw)

# Cross-fitted AIPW (DML)
cf_aipw <- function(d, X, Y, Z, K = 5) {
  n <- nrow(d)
  fld <- sample(rep(seq_len(K), length.out = n))
  sc <- pi_cf <- mu1_cf <- mu0_cf <- rep(NA_real_, n)
  rounds <- data.table(fold = seq_len(K), nrounds_pi = NA_integer_, nrounds_mu = NA_integer_)
  for (k in seq_len(K)) {
    tst <- fld == k
    trn <- !tst
    
    x_trn <- d[[X]][trn]
    y_trn <- d[[Y]][trn]
    z_trn <- d[trn, ..Z]
    
    mod_pi <- cv_xgb(z_trn, x_trn)
    pi_tst <- clip01(pred_xgb(mod_pi, d[tst, ..Z]))
    
    mod_mu <- cv_xgb(data.table(x = x_trn, z_trn), y_trn)
    mu1_tst <- pred_xgb(mod_mu, data.table(x = d[[X]][tst], d[tst, ..Z]), do_x = 1, X = "x")
    mu0_tst <- pred_xgb(mod_mu, data.table(x = d[[X]][tst], d[tst, ..Z]), do_x = 0, X = "x")
    # tuned rounds are reused in the sensitivity analysis
    rounds[k, `:=`(nrounds_pi = xgb.get.num.boosted.rounds(mod_pi),
                   nrounds_mu = xgb.get.num.boosted.rounds(mod_mu))]
    
    x_tst <- d[[X]][tst]
    y_tst <- d[[Y]][tst]
    pi_cf[tst] <- pi_tst; mu1_cf[tst] <- mu1_tst; mu0_cf[tst] <- mu0_tst
    sc[tst] <- 
      (mu1_tst - mu0_tst) + x_tst * (y_tst - mu1_tst) / pi_tst - 
      (1 - x_tst) * (y_tst - mu0_tst) / (1 - pi_tst)
  }
  list(
    ate = mean(sc),
    sd = sqrt(var(sc) / n),
    sc = sc,
    pi = pi_cf, mu1 = mu1_cf, mu0 = mu0_cf,
    fold = fld, rounds = rounds
  )
}

K_FOLDS <- 5
dml <- cf_aipw(analysis, X, Y, Z, K = K_FOLDS)
ci_dml <- c(dml$ate - 1.96 * dml$sd, dml$ate + 1.96 * dml$sd)
report_estimate(dml$ate, ci_dml)

# Save results for the table scripts
estimates <- data.table(
  method   = c("TV (naive)", "IPW", "Outcome regression (xgb)", "Logistic GLM",
               "AIPW", "Cross-fitted AIPW (DML)"),
  estimate = c(TV, ATE_ipw, ATE_xgb, ATE_glm, ATE_aipw, dml$ate),
  ci_low   = c(NA, ci_ipw[1], ci_xgb[1], ci_glm[1], ci_aipw[1], ci_dml[1]),
  ci_high  = c(NA, ci_ipw[2], ci_xgb[2], ci_glm[2], ci_aipw[2], ci_dml[2])
)
# only the reported methods
estimates <- estimates[method %in% c("TV (naive)", "IPW", "Cross-fitted AIPW (DML)")]
fwrite(estimates, file.path(OUT_DIR, "estimates.csv"))

# DML: shipping rate with and without promotion
psi1 <- dml$mu1 + x * (y - dml$mu1) / dml$pi
psi0 <- dml$mu0 + (1 - x) * (y - dml$mu0) / (1 - dml$pi)
EY1 <- mean(psi1); EY0 <- mean(psi0)
share_trimmed <- mean(dml$pi <= TRIM | dml$pi >= 1 - TRIM)

dml_summary <- data.table(
  n = length(y), n_promoted = sum(x), n_not = sum(1 - x),
  shipped_if_promoted_pp = 100 * EY1, shipped_if_not_pp = 100 * EY0,
  ate_pp = 100 * dml$ate, se_pp = 100 * dml$sd,
  ci_low_pp = 100 * ci_dml[1], ci_high_pp = 100 * ci_dml[2],
  relative_pct = 100 * dml$ate / EY0,
  folds = K_FOLDS, splits = 1, trimming = paste0("[", TRIM, ", ", 1 - TRIM, "]"),
  share_trimmed = share_trimmed
)
fwrite(dml_summary, file.path(OUT_DIR, "dml_summary.csv"))

# Overlap: propensity percentiles by group
overlap <- data.table(
  group = c("Promoted", "Not promoted"),
  p01 = c(quantile(dml$pi[x == 1], 0.01), quantile(dml$pi[x == 0], 0.01)),
  p50 = c(median(dml$pi[x == 1]),         median(dml$pi[x == 0])),
  p99 = c(quantile(dml$pi[x == 1], 0.99), quantile(dml$pi[x == 0], 0.99))
)
fwrite(overlap, file.path(OUT_DIR, "dml_overlap.csv"))

# Balance: standardized mean differences before and after weighting
zm <- as.matrix(z)
w  <- ifelse(x == 1, 1 / dml$pi, 1 / (1 - dml$pi))
smd <- function(v, wts) {
  m1 <- weighted.mean(v[x == 1], wts[x == 1]); m0 <- weighted.mean(v[x == 0], wts[x == 0])
  s  <- sqrt((var(v[x == 1]) + var(v[x == 0])) / 2)
  if (s == 0) return(0)
  (m1 - m0) / s
}
balance <- data.table(
  covariate     = Z,
  mean_promoted = sapply(Z, function(v) mean(zm[x == 1, v])),
  mean_not      = sapply(Z, function(v) mean(zm[x == 0, v])),
  smd_before    = sapply(Z, function(v) smd(zm[, v], rep(1, length(x)))),
  smd_after     = sapply(Z, function(v) smd(zm[, v], w))
)
fwrite(balance, file.path(OUT_DIR, "dml_balance.csv"))

# Held-out performance of the nuisance models
auc <- function(p, lab) {
  r  <- rank(p)
  n1 <- as.numeric(sum(lab == 1)); n0 <- as.numeric(sum(lab == 0))   # numeric to avoid integer overflow
  (sum(r[lab == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
logloss <- function(p, lab) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  -mean(lab * log(p) + (1 - lab) * log(1 - p))
}
mu_obs <- ifelse(x == 1, dml$mu1, dml$mu0)
nuisance <- data.table(
  model            = c("Propensity P(D=1|Z)", "Outcome P(Y=1|D,Z)"),
  auc              = c(auc(dml$pi, x), auc(mu_obs, y)),
  logloss          = c(logloss(dml$pi, x), logloss(mu_obs, y)),
  logloss_baseline = c(logloss(rep(mean(x), length(x)), x),
                       logloss(rep(mean(y), length(y)), y))
)
fwrite(nuisance, file.path(OUT_DIR, "dml_nuisance_performance.csv"))

# Per-customer predictions (for the E-value)
pred <- copy(analysis)[, `:=`(pi_cf = dml$pi, mu1_cf = dml$mu1, mu0_cf = dml$mu0, psi = dml$sc)]
saveRDS(pred, file.path(OUT_DIR, "analysis_with_predictions.rds"))

# Folds and tuned xgboost rounds, reused by the sensitivity analysis
saveRDS(data.table(jid = analysis$jid, fold = dml$fold), file.path(OUT_DIR, "dml_folds.rds"))
dml_tuning <- copy(dml$rounds)[, `:=`(
  objective = "binary:logistic", max_depth = 6, eta = 0.3,   # xgboost defaults
  nrounds_pi_full = xgb.get.num.boosted.rounds(xgb_x_z),
  nrounds_mu_full = xgb.get.num.boosted.rounds(xgb_y_xz)
)]
fwrite(dml_tuning, file.path(OUT_DIR, "dml_tuning.csv"))
print(dml_tuning)

cat("Saved dml_folds.rds, dml_tuning.csv, estimates.csv, dml_summary.csv, dml_overlap.csv, dml_balance.csv,",
    "dml_nuisance_performance.csv, analysis_with_predictions.rds in Clean Fingerhut Data 20261210/\n")