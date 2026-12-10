# =============================================================================
# table2_assumptions.R
# Table 2: checks of the assumptions DML relies on (shown before the results).
# The E-value (sensitivity to unmeasured confounding) is reported with the
# sensitivity analysis, not here.
# Needs : Clean Fingerhut Data 20261210/analysis_data.rds, Clean Fingerhut Data 20261210/analysis_key.rds, Clean Fingerhut Data 20261210/design_checks.rds
#         (03_build_analysis_data.R)
#         Clean Fingerhut Data 20261210/dml_summary.csv, dml_overlap.csv, dml_balance.csv,
#         dml_nuisance_performance.csv
#         (04_estimate_effects_xgb.R)
# Writes: paper/table2_assumptions.docx (Word) and paper/table2_assumptions.csv
# Packages: data.table, flextable, officer
# =============================================================================
library(data.table)
library(flextable)
dir.create("paper", showWarnings = FALSE)

an     <- readRDS("Clean Fingerhut Data 20261210/analysis_data.rds")
key    <- readRDS("Clean Fingerhut Data 20261210/analysis_key.rds")
checks <- readRDS("Clean Fingerhut Data 20261210/design_checks.rds")
dml    <- fread("Clean Fingerhut Data 20261210/dml_summary.csv")
over   <- fread("Clean Fingerhut Data 20261210/dml_overlap.csv")
bal    <- fread("Clean Fingerhut Data 20261210/dml_balance.csv")
nuis   <- fread("Clean Fingerhut Data 20261210/dml_nuisance_performance.csv")

# ---- Values --------------------------------------------------------------------
APPROVED_EVENTS <- c("application_web_approved", "application_phone_approved")
ties_total <- checks$t0_ties[!event_name %in% APPROVED_EVENTS, sum(N)]   # excluding the approval itself
ties_promo <- checks$t0_ties[event_name == "promotion_created", sum(N)]
followup   <- mean(key$follow_end <= checks$data_end)
treated    <- mean(an$D)
trimmed    <- dml$share_trimmed
max_smd    <- max(abs(bal$smd_after))
n_smd_bad  <- sum(abs(bal$smd_after) > 0.1)
max_smd_b  <- max(abs(bal$smd_before))
auc_ps     <- nuis$auc[1]; auc_out <- nuis$auc[2]
ll_ok      <- all(nuis$logloss < nuis$logloss_baseline)
leak       <- key[, mean(D == 0 & !is.na(purch_time) & purch_time <= window_end)]

verdict <- function(ok) ifelse(ok, "Met", "Check")

tab <- data.table(
  assumption = c("Exchangeability (no unmeasured confounding)",
                 "Positivity (overlap)", "Positivity (overlap)", "Positivity (overlap)",
                 "Adjustment works (balance)",
                 "Models informative", "Models informative",
                 "Temporal order", "Complete outcome data",
                 "No early-buyer bias",
                 "Consistency", "No interference"),
  requires = c("Given the confounders, promotion is as good as random",
               "Both groups exist at all confounder values", "", "",
               "Weighting removes measured imbalances",
               "Nuisance models predict better than chance", "",
               "Confounders before treatment, treatment before outcome",
               "Every customer's outcome window is observed",
               "Untreated group not filled with customers who bought before any promotion could arrive",
               "\"Promoted in the window\" is one well-defined treatment",
               "One customer's promotion does not affect another's outcome"),
  check = c("Not testable",
            "Share promoted",
            "Propensity, 1st-99th percentile (promoted / not promoted)",
            "Share of propensities at the trimming limits",
            "Max |SMD| after weighting (before)",
            "AUC, held-out: propensity / outcome",
            "Log loss below a model predicting the average",
            "Other events at exactly time zero (promotions), excluded from both",
            "Share with outcome window ending before the data end",
            "Untreated who bought inside the treatment window",
            "Not testable", "Not testable"),
  result = c("See sensitivity analysis",
             sprintf("%.1f%%", 100 * treated),
             sprintf("%.2f-%.2f / %.2f-%.2f", over$p01[1], over$p99[1], over$p01[2], over$p99[2]),
             sprintf("%.2f%%", 100 * trimmed),
             sprintf("%.3f (%.3f); %d above 0.1", max_smd, max_smd_b, n_smd_bad),
             sprintf("%.3f / %.3f", auc_ps, auc_out),
             ifelse(ll_ok, "Yes, both models", "No"),
             sprintf("%s (%s)", format(ties_total, big.mark = ","), format(ties_promo, big.mark = ",")),
             sprintf("%.1f%%", 100 * followup),
             sprintf("%.1f%%", 100 * leak),
             "Promotion type not recorded", "Promotions are individual offers"),
  assessment = c("Argued (DAG)",
                 verdict(treated > 0.05 & treated < 0.95),
                 verdict(over$p01[1] > 0.01 & over$p99[2] < 0.99),
                 verdict(trimmed < 0.01),
                 verdict(max_smd < 0.1),
                 verdict(auc_ps > 0.5 & auc_out > 0.5),
                 verdict(ll_ok),
                 "Met by design",
                 verdict(followup == 1),
                 verdict(leak < 0.05),
                 "Argued", "Argued")
)
fwrite(tab, "paper/table2_assumptions.csv")

# ---- Word table ----------------------------------------------------------------
ft <- flextable(as.data.frame(tab))
ft <- set_header_labels(ft, assumption = "Assumption", requires = "What it requires",
                        check = "Check", result = "Result", assessment = "Assessment")
ft <- merge_v(ft, j = "assumption")
ft <- add_header_lines(ft, "Table 2. Assumption checks for the DML analysis")
ft <- add_footer_lines(ft, paste(
  "SMD = standardized mean difference. AUC = area under the ROC curve on held-out folds (0.5 = chance).",
  "\"Check\" means the result does not meet the usual target and should be discussed."))
ft <- theme_booktabs(ft)
ft <- padding(ft, padding.top = 2, padding.bottom = 2, part = "all")
ft <- font(ft, fontname = "Times New Roman", part = "all")
ft <- fontsize(ft, size = 9, part = "all")
ft <- valign(ft, valign = "top", part = "body")
ft <- width(ft, j = c("assumption", "requires", "check", "result", "assessment"),
            width = c(1.3, 1.9, 1.9, 1.3, 1.0))
save_as_docx(ft, path = "paper/table2_assumptions.docx")
cat("Saved paper/table2_assumptions.docx\n")