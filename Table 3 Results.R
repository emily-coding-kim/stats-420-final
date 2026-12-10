# =============================================================================
# table3_results.R
# Table 3: effect of a promotion on shipping -- naive difference, IPW, DML.
# Needs : output/estimates.csv, output/dml_summary.csv   (04_estimate_effects_xgb.R)
# Writes: paper/table3_results.docx (Word) and paper/table3_results.csv
# Packages: data.table, flextable, officer
# =============================================================================
library(data.table)
library(flextable)
dir.create("paper", showWarnings = FALSE)

est <- fread("Clean Fingerhut Data 20261210/estimates.csv")
dml <- fread("Clean Fingerhut Data 20261210/dml_summary.csv")
an     <- readRDS("Clean Fingerhut Data 20261210/analysis_data.rds")
Y_DAYS <- readRDS("Clean Fingerhut Data 20261210/design_checks.rds")$settings$Y_FROM_APPROVAL
z      <- qnorm(0.975)

# ---- Unadjusted difference: two-sample SE, computed from the data --------------
y <- an$Y; x <- an$D
tv    <- mean(y[x == 1]) - mean(y[x == 0])
se_tv <- sqrt(var(y[x == 1]) / sum(x == 1) + var(y[x == 0]) / sum(x == 0))

# ---- IPW: SE from the saved interval (estimates.csv has no SE column) ----------
# SE = CI width / (2 x 1.96). If the file already has an SE column, that is used.
ipw <- est[method == "IPW"]
se_ipw <- if ("se" %in% names(ipw) && !is.na(ipw$se)) ipw$se else (ipw$ci_high - ipw$ci_low) / (2 * z)
ci_ipw <- c(ipw$ci_low, ipw$ci_high)        # keep the interval as estimated

# ---- DML: estimate and SE from the DML summary ---------------------------------
dml_est <- dml$ate_pp / 100
dml_se  <- dml$se_pp / 100
ci_dml  <- c(dml$ci_low_pp, dml$ci_high_pp) / 100

# ---- Lecture-format table (values in percentage points) -------------------------
row <- function(model, e, se, ci) data.table(
  Model = model, `Treatment estimate` = 100 * e, SE = 100 * se,
  `95% CI lower` = 100 * ci[1], `95% CI upper` = 100 * ci[2], `CI width` = 100 * diff(ci))

comparison <- rbind(
  row("Unadjusted difference", tv, se_tv, tv + c(-z, z) * se_tv),
  row("Inverse probability weighting (IPW)", ipw$estimate, se_ipw, ci_ipw),
  row("Double machine learning (DML)", dml_est, dml_se, ci_dml)
)
fwrite(comparison, "paper/table3_results.csv")
print(comparison)

# ---- Word table -------------------------------------------------------------------
ft <- flextable(as.data.frame(comparison))
ft <- colformat_double(ft, j = 2:6, digits = 2)
ft <- add_header_lines(ft, paste0("Table 3. Effect of a promotion on the probability that an order ships within ",
                                  Y_DAYS, " days of approval (percentage points)"))
ft <- add_footer_lines(ft, c(
  paste0("n = ", format(dml$n, big.mark = ","), " customers (", format(dml$n_promoted, big.mark = ","),
         " promoted). DML: ", dml$folds, "-fold cross-fitting; propensities trimmed to ", dml$trimming, "."),
  "Unadjusted: two-sample SE, 95% CI = estimate +/- 1.96 SE. DML: SE = sd(DML score) / sqrt(n), 95% CI = estimate +/- 1.96 SE.",
  "IPW: 95% CI from a bootstrap over customers with the propensity model held fixed; SE derived as CI width / 3.92.",
  paste0("Estimated shipping rate if all customers were promoted: ", sprintf("%.1f%%", dml$shipped_if_promoted_pp),
         "; if none were: ", sprintf("%.1f%%", dml$shipped_if_not_pp), " (DML)."),
  "Assumption checks are reported in Table 2."))
ft <- theme_booktabs(ft)
ft <- padding(ft, padding.top = 2, padding.bottom = 2, part = "all")
ft <- font(ft, fontname = "Times New Roman", part = "all")
ft <- fontsize(ft, size = 10, part = "all")
ft <- align(ft, j = 2:6, align = "center", part = "all")
ft <- autofit(ft)
save_as_docx(ft, path = "paper/table3_results.docx")
cat("Saved paper/table3_results.docx\n")