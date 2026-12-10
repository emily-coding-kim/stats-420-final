library(data.table)
library(xgboost)
setwd("/Users/angeliquerubio/Desktop/STATS 420")
# load in data (output of the analysis-data cleaning script)
analysis <- readRDS("Clean Fingerhut Data 20261210/analysis_data.rds")
set.seed(2026)
######### Define primary outcome and exposure
X <- "D"
Y <- "Y"
Z <- setdiff(names(analysis), c(X, Y, "jid"))
######### Define confounders


x <- analysis[[X]]
y <- analysis[[Y]]
z <-analysis[, ..Z]

### helper functions
TRIM <- 0.01
clip01 <- function(p, eps = TRIM) pmin(pmax(p, eps), 1 - eps)

#
report_estimate <- function(est, ci, digits = 1) {
  f <- function(v) sprintf(paste0("%.", digits, "f%%"), 100 * unname(v))
  cat(f(est), " [ ", f(ci[1]), " , ", f(ci[2]), " ]\n", sep = "")
}
######## Compute TV
TV <- mean(y[x==1]) - mean(y[x==0])
TV

########### IPW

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

########
#Outcome Regression
#
xgb_y_xz <- cv_xgb(data.table(x = x, z), y) # Line 1
mu1 <- pred_xgb(xgb_y_xz, data.table(x = x, z), do_x = 1, X = "x") # Line 2
mu0 <- pred_xgb(xgb_y_xz, data.table(x = x, z), do_x = 0, X = "x") # Line 3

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

######
#Logistic GLM
#
# month enters as a categorical variable, not a straight-line trend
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

## Augmented IPW
# nuisance fits already available from regresion, IPW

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

## cross-fitted IPW
cf_aipw <- function(d, X, Y, Z, K = 5) {
  n <- nrow(d)
  fld <- sample(rep(seq_len(K), length.out = n))
  sc <- pi_cf <- mu1_cf <- mu0_cf <- rep(NA_real_, n)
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
    
    x_tst <- d[[X]][tst]
    y_tst <- d[[Y]][tst]
    pi_cf[tst] <- pi_tst; mu1_cf[tst] <- mu1_tst; mu0_cf[tst] <- mu0_tst   # keep for diagnostics
    sc[tst] <- 
      (mu1_tst - mu0_tst) + x_tst * (y_tst - mu1_tst) / pi_tst - 
      (1 - x_tst) * (y_tst - mu0_tst) / (1 - pi_tst)
  }
  list(
    ate = mean(sc),
    sd = sqrt(var(sc) / n),
    sc = sc,
    pi = pi_cf, mu1 = mu1_cf, mu0 = mu0_cf
  )
}

K_FOLDS <- 5
dml <- cf_aipw(analysis, X, Y, Z, K = K_FOLDS)
ci_dml <- c(dml$ate - 1.96 * dml$sd, dml$ate + 1.96 * dml$sd)
report_estimate(dml$ate, ci_dml)


# =============================================================================
# SAVE RESULTS FOR THE TABLE SCRIPTS (table2_results.R, table3_assumptions.R)
# =============================================================================
# ---- All estimates -----------------------------------------------------------
estimates <- data.table(
  method   = c("TV (naive)", "IPW", "Outcome regression (xgb)", "Logistic GLM",
               "AIPW", "Cross-fitted AIPW (DML)"),
  estimate = c(TV, ATE_ipw, ATE_xgb, ATE_glm, ATE_aipw, dml$ate),
  ci_low   = c(NA, ci_ipw[1], ci_xgb[1], ci_glm[1], ci_aipw[1], ci_dml[1]),
  ci_high  = c(NA, ci_ipw[2], ci_xgb[2], ci_glm[2], ci_aipw[2], ci_dml[2])
)
# Keep only the methods you report (e.g. naive, IPW, DML):
estimates <- estimates[method %in% c("TV (naive)", "IPW", "Cross-fitted AIPW (DML)")]
fwrite(estimates, "Clean Fingerhut Data 20261210/estimates.csv")

# ---- DML in detail: shipping rate with / without promotion ------------------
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
fwrite(dml_summary, "Clean Fingerhut Data 20261210/dml_summary.csv")

# ---- Overlap: propensity percentiles by group --------------------------------
overlap <- data.table(
  group = c("Promoted", "Not promoted"),
  p01 = c(quantile(dml$pi[x == 1], 0.01), quantile(dml$pi[x == 0], 0.01)),
  p50 = c(median(dml$pi[x == 1]),         median(dml$pi[x == 0])),
  p99 = c(quantile(dml$pi[x == 1], 0.99), quantile(dml$pi[x == 0], 0.99))
)
fwrite(overlap, "Clean Fingerhut Data 20261210/dml_overlap.csv")

# ---- Balance: standardized mean differences before / after weighting ---------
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
fwrite(balance, "Clean Fingerhut Data 20261210/dml_balance.csv")

# ---- How well the nuisance models predict (held-out, cross-fitted) -----------
auc <- function(p, lab) {
  r  <- rank(p)
  n1 <- as.numeric(sum(lab == 1)); n0 <- as.numeric(sum(lab == 0))   # numeric: avoids integer overflow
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
fwrite(nuisance, "Clean Fingerhut Data 20261210/dml_nuisance_performance.csv")

# ---- Per-customer predictions (for the E-value in table 3) --------------------
pred <- copy(analysis)[, `:=`(pi_cf = dml$pi, mu1_cf = dml$mu1, mu0_cf = dml$mu0, psi = dml$sc)]
saveRDS(pred, "Clean Fingerhut Data 20261210/analysis_with_predictions.rds")

cat("Saved estimates.csv, dml_summary.csv, dml_overlap.csv, dml_balance.csv,",
    "dml_nuisance_performance.csv, analysis_with_predictions.rds in Clean Fingerhut Data 20261210/\n")