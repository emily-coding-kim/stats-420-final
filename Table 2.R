# =============================================================================
# table2_results.R
# Table 2: effect of a promotion on shipping -- naive difference, IPW, DML.
# Needs : Clean Fingerhut Data 20261210/estimates.csv, Clean Fingerhut Data 20261210/dml_summary.csv   (04_estimate_effects_xgb.R)
# Writes: paper/table2_results.docx (Word) and paper/table2_results.csv
# Packages: data.table, flextable, officer
# =============================================================================
library(data.table)
library(flextable)
source("00 Load Data.R")   # paths and data loaders

est <- fread(file.path(OUT_DIR, "estimates.csv"))
dml <- fread(file.path(OUT_DIR, "dml_summary.csv"))
Y_DAYS <- readRDS(file.path(OUT_DIR, "design_checks.rds"))$settings$Y_FROM_APPROVAL

pp  <- function(v) ifelse(is.na(v), "", sprintf("%.2f", 100 * v))
names_nice <- c("TV (naive)"               = "Unadjusted difference",
                "IPW"                      = "Inverse probability weighting (IPW)",
                "Outcome regression (xgb)" = "Outcome regression",
                "Logistic GLM"             = "Logistic regression (g-computation)",
                "AIPW"                     = "Augmented IPW (no cross-fitting)",
                "Cross-fitted AIPW (DML)"  = "Double machine learning (DML)")
interval <- c("TV (naive)"               = "-",
              "IPW"                      = "Bootstrap (a)",
              "Outcome regression (xgb)" = "Bootstrap (a)",
              "Logistic GLM"             = "Bootstrap (a)",
              "AIPW"                     = "Bootstrap (a)",
              "Cross-fitted AIPW (DML)"  = "Influence function (b)")

tab <- est[, .(method = names_nice[method],
               estimate = pp(estimate),
               ci = ifelse(is.na(ci_low), "-", paste0(pp(ci_low), " to ", pp(ci_high))),
               interval = interval[method])]

# DML row: median over fold splits (more stable than a single split)
tab[method == "Double machine learning (DML)",
    `:=`(estimate = sprintf("%.2f", dml$ate_pp),
         ci = sprintf("%.2f to %.2f", dml$ci_low_pp, dml$ci_high_pp))]

# Extra DML detail
detail <- data.table(
  method = c(paste0("Shipping rate if all promoted (DML)"),
             paste0("Shipping rate if none promoted (DML)"),
             "Relative change (DML)"),
  estimate = c(sprintf("%.1f%%", dml$shipped_if_promoted_pp),
               sprintf("%.1f%%", dml$shipped_if_not_pp),
               sprintf("%+.1f%%", dml$relative_pct)),
  ci = "", interval = "")

out <- rbind(tab, detail)
fwrite(out, file.path(PAPER_DIR, "table2_results.csv"))

# ---- Word table ----------------------------------------------------------------
ft <- flextable(as.data.frame(out))
ft <- set_header_labels(ft, method = "Method", estimate = "Effect (pp)",
                        ci = "95% CI", interval = "Interval")
ft <- add_header_lines(ft, paste0("Table 2. Effect of a promotion on the probability that an order ships within ",
                                  Y_DAYS, " days of approval"))
ft <- add_footer_lines(ft, c(
  paste0("pp = percentage points. n = ", format(dml$n, big.mark = ","), " customers (",
         format(dml$n_promoted, big.mark = ","), " promoted). DML: ", dml$folds,
         "-fold cross-fitting, median over ", dml$splits, " random fold splits; propensities trimmed to ",
         dml$trimming, "."),
  "(a) Bootstrap over customers with the fitted models held fixed; ignores model-fitting uncertainty, so intervals are too narrow.",
  "(b) Based on the variance of the DML score, including the variation across fold splits."))
ft <- theme_booktabs(ft)
ft <- padding(ft, padding.top = 2, padding.bottom = 2, part = "all")
ft <- hline(ft, i = nrow(tab), border = officer::fp_border(width = 0.75))   # line before DML detail
ft <- font(ft, fontname = "Times New Roman", part = "all")
ft <- fontsize(ft, size = 10, part = "all")
ft <- align(ft, j = c("estimate", "ci", "interval"), align = "center", part = "all")
ft <- autofit(ft)
save_as_docx(ft, path = file.path(PAPER_DIR, "table2_results.docx"))
cat("Saved paper/table2_results.docx\n")