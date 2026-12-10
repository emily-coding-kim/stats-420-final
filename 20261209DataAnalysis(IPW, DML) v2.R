library(data.table)
library(xgboost)

# load in data
######### Define primary outcome and exposure
X <- "D"
Y <- "Y"
Z <- setdiff(names(analysis), c(X, Y, "jid"))
######### Define confounders


x <- analysis[[X]]
y <- analysis[[Y]]
z <-analysis[, ..Z]

### helper functions
if (!exists("clip01")) clip01 <- function(p, eps = 0.01) pmin(pmax(p, eps), 1 - eps)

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
fit <- glm(reformulate(c(X, Z), response = Y), data = analysis, family = binomial())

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
  sc <- rep(NA_real_, n)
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
    sc[tst] <- 
      (mu1_tst - mu0_tst) + x_tst * (y_tst - mu1_tst) / pi_tst - 
      (1 - x_tst) * (y_tst - mu0_tst) / (1 - pi_tst)
  }
  list(
    ate = mean(sc),
    sd = sqrt(var(sc) / n),
    sc = sc
  )
}

dml <- cf_aipw(analysis, X, Y, Z, K = 2)
ci_dml <- c(dml$ate - 1.96 * dml$sd, dml$ate + 1.96 * dml$sd)
report_estimate(dml$ate, ci_dml)
