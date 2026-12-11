# Sensitivity of the DML promotion effect to unobserved confounding: E-value and
# leave-one-confounder-out benchmarks. Run after the DML script (needs analysis_with_predictions.rds).

library(data.table)
library(xgboost)
source("00 Load Data.R")

# Settings (each can be set before sourcing this file)
# Reported TRR: "dml" (ratio of mean AIPW pseudo-outcomes) or "plugin" (mean(mu1) / mean(mu0))
if (!exists("TRR_SOURCE")) TRR_SOURCE <- "dml"

# CI for the E-value: "none", "delta" (delta method on log TRR) or "bootstrap"
if (!exists("EVALUE_CI")) EVALUE_CI <- "delta"
if (!exists("N_BOOT"))    N_BOOT    <- 500

# Rows for the benchmark models: NULL = full data, a number = random subsample of that size
if (!exists("SUBSAMPLE_N")) SUBSAMPLE_N <- NULL

# Benchmark only these confounders (NULL = all)
if (!exists("BENCH_ONLY")) BENCH_ONLY <- NULL

# xgboost for the benchmarks: "dml" (re-tune rounds by CV, slow), "class" (max_depth 3, eta 0.05, 150 rounds),
# or "dml_fixed" (reuse the DML script's tuned rounds per fold from dml_tuning.csv: U model = propensity, Y model = outcome)
if (!exists("XGB_SETTINGS")) XGB_SETTINGS <- "dml_fixed"

# Coding of each confounder as U: cuts (category start values, e.g. c(0, 1, 2, 5) = 0/1/2-4/5+),
# groups (unordered groups covering all values), raw = TRUE (each value its own category), or skip = TRUE
if (!exists("U_CODING")) U_CODING <- list(
  promo_before_approval                            = list(cuts = c(0, 1)),
  `contact_catalog_.mail.`                         = list(cuts = c(0, 1)),
  `contact_catalog_.email._.experian.`             = list(cuts = c(0, 1)),
  `contact_pre.application_.3rd_party_affiliates.` = list(cuts = c(0, 1)),
  contact_site_registration                        = list(cuts = c(0, 1)),
  contact_fingerhut_university                     = list(cuts = c(0, 1)),
  eng_begin_checkout                               = list(cuts = c(0, 1)),
  eng_browse_products                              = list(cuts = c(0, 1, 2, 5)),
  eng_campaign_click                               = list(cuts = c(0, 1, 2)),
  eng_campaignemail_clicked                        = list(cuts = c(0, 1, 2)),
  month                                            = list(groups = setNames(as.list(1:12), month.abb))
)

K_FOLDS   <- 5
SEED      <- 2026
TRIM      <- 0.01     # propensity clipping, as in the DML script
SMALL_N   <- 3000     # warn if a category has fewer customers than this
SMALL_PCT <- 0.01     # or a smaller share of rows than this
TINY_P    <- 0.001    # warn if an average predicted probability is below this

# Load data
analysis <- get_clean("analysis", "analysis_data.rds", copy = FALSE)
pred     <- readRDS(file.path(OUT_DIR, "analysis_with_predictions.rds"))
Z_ALL    <- setdiff(names(analysis), c("jid", "D", "Y"))

# Check settings
missing <- c(
  if (!isTRUE(TRR_SOURCE %in% c("dml", "plugin"))) "TRR_SOURCE",
  if (!isTRUE(EVALUE_CI %in% c("none", "delta", "bootstrap"))) "EVALUE_CI",
  if (!is.null(SUBSAMPLE_N) && is.na(SUBSAMPLE_N[1])) "SUBSAMPLE_N",
  if (!isTRUE(XGB_SETTINGS %in% c("dml", "class", "dml_fixed"))) "XGB_SETTINGS",
  sprintf("U_CODING$%s", setdiff(Z_ALL, names(Filter(Negate(is.null), U_CODING))))
)
if (length(missing)) {
  stop("Undecided settings:\n  ",
       paste(missing, collapse = "\n  "))
}
extra <- setdiff(names(U_CODING), Z_ALL)
if (length(extra)) warning("U_CODING entries not in the analysis data (ignored): ",
                           paste(extra, collapse = ", "))

# TRR and E-value
evalue <- function(rr) {
  if (is.na(rr)) return(NA_real_)
  if (rr < 1) rr <- 1 / rr
  rr + sqrt(rr * (rr - 1))
}
# E-value for the CI limit closest to 1 (VanderWeele & Ding 2017); 1 if the CI contains 1
evalue_ci <- function(lo, hi) {
  if (lo <= 1 && hi >= 1) return(1)
  evalue(if (lo > 1) lo else hi)
}

d    <- pred$D; y <- pred$Y
pi_c <- pmin(pmax(pred$pi_cf, TRIM), 1 - TRIM)
psi1 <- pred$mu1_cf + d * (y - pred$mu1_cf) / pi_c
psi0 <- pred$mu0_cf + (1 - d) * (y - pred$mu0_cf) / (1 - pi_c)

trr_tab <- data.table(
  source = c("dml", "plugin"),
  p_do1  = c(mean(psi1), mean(pred$mu1_cf)),
  p_do0  = c(mean(psi0), mean(pred$mu0_cf))
)
trr_tab[, TRR := p_do1 / p_do0]
trr_tab[, e_value := sapply(TRR, evalue)]
trr_tab[, reported := source == TRR_SOURCE]

TRR <- trr_tab[source == TRR_SOURCE, TRR]

ci <- c(NA_real_, NA_real_)
if (EVALUE_CI == "delta") {
  # influence function of log(E[psi1] / E[psi0])
  if_log <- (psi1 - mean(psi1)) / mean(psi1) - (psi0 - mean(psi0)) / mean(psi0)
  if (TRR_SOURCE == "plugin") {
    # plug-in TRR has no pseudo-outcome, so its SE uses the AIPW influence function
    message("Delta-method CI for the plug-in TRR uses the AIPW influence function.")
  }
  se_log <- sd(if_log) / sqrt(length(if_log))
  ci <- exp(log(TRR) + c(-1, 1) * 1.96 * se_log)
} else if (EVALUE_CI == "bootstrap") {
  set.seed(SEED)
  a1 <- if (TRR_SOURCE == "dml") psi1 else pred$mu1_cf
  a0 <- if (TRR_SOURCE == "dml") psi0 else pred$mu0_cf
  boot <- replicate(N_BOOT, {
    b <- sample.int(length(a1), replace = TRUE)
    log(mean(a1[b]) / mean(a0[b]))
  })
  # basic bootstrap interval on the log scale
  ci <- exp(c(2 * log(TRR) - quantile(boot, 0.975), 2 * log(TRR) - quantile(boot, 0.025)))
}

evalue_out <- trr_tab[, .(source, reported, p_do1, p_do0, TRR, e_value)]
evalue_out[, `:=`(ci_method = EVALUE_CI, TRR_ci_low = NA_real_, TRR_ci_high = NA_real_,
                  e_value_ci = NA_real_)]
if (EVALUE_CI != "none") {
  evalue_out[source == TRR_SOURCE, `:=`(TRR_ci_low = unname(ci[1]), TRR_ci_high = unname(ci[2]),
                                        e_value_ci = evalue_ci(ci[1], ci[2]))]
}
print(evalue_out)

# Leave-one-confounder-out benchmarks: each confounder plays U, with RR_XU and RR_UY estimated
# conditional on the others (cross-fitted), then adj_lower = TRR * (RR_XU + RR_UY - 1) / (RR_XU * RR_UY)

# Returns category code (1..K), labels, and whether categories are ordered
code_u <- function(v, spec) {
  if (!is.null(spec$cuts)) {
    cuts <- sort(spec$cuts)
    if (min(v) < cuts[1]) stop("cuts must start at or below the minimum value ", min(v))
    code <- findInterval(v, cuts)
    hi   <- c(cuts[-1] - 1, Inf)
    labs <- ifelse(hi == cuts, as.character(cuts),
                   ifelse(is.infinite(hi), paste0(cuts, "+"), paste0(cuts, "-", hi)))
    if (max(v) == cuts[length(cuts)]) labs[length(labs)] <- as.character(cuts[length(cuts)])
    list(code = code, labels = labs, ordered = TRUE)
  } else if (!is.null(spec$groups)) {
    vals <- unlist(spec$groups)
    if (anyDuplicated(vals)) stop("a value appears in more than one group")
    if (!all(unique(v) %in% vals)) stop("groups do not cover values: ",
                                        paste(setdiff(unique(v), vals), collapse = ", "))
    grp  <- rep(seq_along(spec$groups), lengths(spec$groups))
    list(code = grp[match(v, vals)], labels = names(spec$groups), ordered = FALSE)
  } else if (isTRUE(spec$raw)) {
    lv <- sort(unique(v))
    list(code = match(v, lv), labels = as.character(lv), ordered = TRUE)
  } else stop("unknown U_CODING spec")
}

# U as model input: category index if ordered, dummies if unordered
u_features <- function(code, K, ordered) {
  if (ordered) return(data.table(U = code))
  m <- sapply(2:K, function(k) as.numeric(code == k))
  m <- matrix(m, ncol = K - 1)
  setnames(as.data.table(m), paste0("U_", 2:K))
}

# role = "u" (model for U) or "y" (model for Y); k = fold, used by "dml_fixed"
if (XGB_SETTINGS == "dml_fixed") {
  dml_tuning <- fread(file.path(OUT_DIR, "dml_tuning.csv"))
  if (nrow(dml_tuning) != K_FOLDS) stop("dml_tuning.csv has ", nrow(dml_tuning), " folds, expected ", K_FOLDS)
}
fit_xgb <- function(Xdt, label, num_class = NULL, role, k) {
  params <- if (is.null(num_class)) {
    list(objective = "binary:logistic", eval_metric = "logloss")
  } else {
    list(objective = "multi:softprob", eval_metric = "mlogloss", num_class = num_class)
  }
  dtrain <- xgb.DMatrix(data = as.matrix(Xdt), label = label)
  if (XGB_SETTINGS == "dml_fixed") {
    params <- c(params, list(max_depth = dml_tuning$max_depth[k], eta = dml_tuning$eta[k]))
    nr <- if (role == "u") dml_tuning$nrounds_pi[k] else dml_tuning$nrounds_mu[k]
    return(xgb.train(params = params, data = dtrain, nrounds = nr, verbose = 0))
  }
  if (XGB_SETTINGS == "class") {
    params <- c(params, list(max_depth = 3, eta = 0.05))
    return(xgb.train(params = params, data = dtrain, nrounds = 150, verbose = 0))
  }
  # "dml": same as cv_xgb() in the DML script
  cv <- xgb.cv(params = params, data = dtrain, nrounds = 1000, nfold = 5,
               early_stopping_rounds = 10, verbose = FALSE)
  best <- cv$best_iteration
  if (is.null(best)) best <- cv$early_stop$best_iteration
  if (is.null(best)) best <- cv$niter
  xgb.train(params = params, data = dtrain, nrounds = best, verbose = 0)
}
# Probabilities as an n x K matrix
pred_prob <- function(mod, Xdt, K) {
  p <- predict(mod, as.matrix(Xdt))
  if (K == 2 && is.null(dim(p))) return(cbind(1 - p, p))
  if (is.null(dim(p))) p <- matrix(p, ncol = K, byrow = TRUE)
  p
}

# Benchmark data and folds
bdat <- analysis
if (!is.null(SUBSAMPLE_N) && SUBSAMPLE_N < nrow(analysis)) {
  set.seed(SEED)
  bdat <- analysis[sort(sample.int(nrow(analysis), SUBSAMPLE_N))]
}
n <- nrow(bdat)
# same cross-fitting folds as the DML estimate
fold_file <- file.path(OUT_DIR, "dml_folds.rds")
if (file.exists(fold_file)) {
  folds <- readRDS(fold_file)
  fld   <- folds$fold[match(bdat$jid, folds$jid)]
  if (anyNA(fld)) stop("dml_folds.rds does not match the analysis data: re-run the DML script")
} else {
  if (XGB_SETTINGS == "dml_fixed") stop("dml_fixed needs dml_folds.rds: re-run the DML script")
  warning("dml_folds.rds not found: drawing new folds")
  set.seed(SEED)
  fld <- sample(rep(seq_len(K_FOLDS), length.out = n))
}
cat("\nBenchmark models on", format(n, big.mark = ","), "customers,",
    K_FOLDS, "folds, xgboost settings:", XGB_SETTINGS, "\n")

benchmark_one <- function(j, spec) {
  t0 <- Sys.time()
  u  <- code_u(bdat[[j]], spec)
  K  <- length(u$labels)
  if (K < 2) stop(j, ": the coding leaves only one category")
  Zo <- setdiff(Z_ALL, j)
  cat_n <- tabulate(u$code, K)
  warn <- character(0)
  small <- cat_n < SMALL_N | cat_n / n < SMALL_PCT
  if (any(small)) warn <- c(warn, paste0("small categories: ",
                                        paste0(u$labels[small], " (n=", cat_n[small], ")", collapse = ", ")))

  sum_xu <- matrix(0, 2, K)          # rows D = 0, 1; columns categories of U
  sum_uy <- matrix(0, 2, K)
  Uf_all <- u_features(u$code, K, u$ordered)
  for (k in seq_len(K_FOLDS)) {
    trn <- fld != k; tst <- !trn
    Xz  <- bdat[, ..Zo]

    # RR_XU: P(U = c | D, Z_-j)
    m_xu <- fit_xgb(data.table(D = bdat$D[trn], Xz[trn]), u$code[trn] - 1,
                    num_class = if (K > 2) K else NULL, role = "u", k = k)
    for (dv in 0:1) {
      p <- pred_prob(m_xu, data.table(D = dv, Xz[tst]), K)
      sum_xu[dv + 1, ] <- sum_xu[dv + 1, ] + colSums(p)
    }

    # RR_UY: P(Y = 1 | D, U, Z_-j)
    m_uy <- fit_xgb(data.table(D = bdat$D[trn], Uf_all[trn], Xz[trn]), bdat$Y[trn], role = "y", k = k)
    for (dv in 0:1) for (cc in seq_len(K)) {
      Uf <- u_features(rep(cc, sum(tst)), K, u$ordered)
      p  <- predict(m_uy, as.matrix(data.table(D = dv, Uf, Xz[tst])))
      sum_uy[dv + 1, cc] <- sum_uy[dv + 1, cc] + sum(p)
    }
  }

  avg_xu <- sum_xu / n; avg_uy <- sum_uy / n
  if (any(avg_xu < TINY_P)) warn <- c(warn, "average P(U = c | D) near 0: RR_XU unstable")
  if (any(avg_uy < TINY_P)) warn <- c(warn, "average P(Y | D, U = c) near 0: RR_UY unstable")

  ratio_xu <- avg_xu[2, ] / avg_xu[1, ]
  RR_XU    <- max(ratio_xu)
  RR_UY    <- max(apply(avg_uy, 1, function(r) max(r) / min(r)))
  adj      <- TRR * (RR_XU + RR_UY - 1) / (RR_XU * RR_UY)

  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  cat(sprintf("  %-48s RR_XU %.3f  RR_UY %.3f  adj_lower %.3f  (%.0f s)\n", j, RR_XU, RR_UY, adj, secs))
  if (length(warn)) cat("    WARNING:", paste(warn, collapse = "; "), "\n")

  data.table(
    hidden_confounder = j,
    coding     = paste(u$labels, collapse = " / "),
    category_n = paste(cat_n, collapse = " / "),
    RR_XU = RR_XU, RR_UY = RR_UY, adj_lower = adj,
    explains_away = adj <= 1,
    warnings = paste(warn, collapse = "; "),
    seconds = round(secs)
  )
}

cat("\nTRR (", TRR_SOURCE, ") = ", round(TRR, 4), "\n", sep = "")
to_run <- Z_ALL[!vapply(Z_ALL, function(j) isTRUE(U_CODING[[j]]$skip), logical(1))]
if (!is.null(BENCH_ONLY)) to_run <- intersect(to_run, BENCH_ONLY)
skipped <- setdiff(Z_ALL, to_run)
if (length(skipped)) cat("Not benchmarked (skip = TRUE):", paste(skipped, collapse = ", "), "\n")

bench <- rbindlist(lapply(to_run, function(j) benchmark_one(j, U_CODING[[j]])))
setorder(bench, adj_lower)

# Outputs
bench_out <- copy(bench)[, `:=`(TRR = TRR, n_benchmark = n, xgb_settings = XGB_SETTINGS)]
fwrite(evalue_out, file.path(PAPER_DIR, "sensitivity_evalue.csv"))
fwrite(bench_out,  file.path(PAPER_DIR, "sensitivity_benchmarks.csv"))
print(bench[, .(hidden_confounder, coding, RR_XU = round(RR_XU, 3), RR_UY = round(RR_UY, 3),
                adj_lower = round(adj_lower, 3), explains_away, seconds)])
cat("\nSaved sensitivity_evalue.csv and sensitivity_benchmarks.csv in", PAPER_DIR, "\n")
