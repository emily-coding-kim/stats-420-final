# Supplementary Table 1: sensitivity to unobserved confounding (E-value and leave-one-confounder-out benchmarks).
library(data.table)
library(flextable)
source("00 Load Data.R")

ev    <- fread(file.path(PAPER_DIR, "sensitivity_evalue.csv"))
bench <- fread(file.path(PAPER_DIR, "sensitivity_benchmarks.csv"))
rep   <- ev[reported == TRUE]

# Readable labels
label_of <- function(v) {
  if (v == "promo_before_approval") return("Promotion before approval")
  if (v == "month")                 return("Month of approval")
  if (grepl("^contact_", v)) return(paste0("Contact: ", trimws(gsub("[._]+", " ", sub("^contact_", "", v)))))
  if (grepl("^eng_", v))     return(paste0("Engagement: ", trimws(gsub("[._]+", " ", sub("^eng_", "", v)))))
  v
}

tab <- bench[order(adj_lower), .(
  `Hidden confounder (benchmark)` = vapply(hidden_confounder, label_of, ""),
  `Coding as U`        = coding,
  `Customers per category` = vapply(strsplit(category_n, " / "), function(x)
    paste(format(as.numeric(x), big.mark = ",", trim = TRUE), collapse = " / "), ""),
  RR_XU = RR_XU, RR_UY = RR_UY,
  `Adjusted TRR lower bound` = adj_lower,
  `Could explain away` = ifelse(explains_away, "Yes", "No"),
  small = nzchar(warnings) & !is.na(warnings)
)]
fwrite(tab[, !"small"], file.path(PAPER_DIR, "supp_table1_sensitivity.csv"))
print(tab)

# Word table; rows with small categories or near-zero probabilities get a *
tab[small == TRUE, `Hidden confounder (benchmark)` := paste0(`Hidden confounder (benchmark)`, " *")]
ft <- flextable(as.data.frame(tab[, !"small"]))
ft <- colformat_double(ft, j = 4:6, digits = 3)
ft <- set_header_labels(ft, RR_XU = "RR(D,U)", RR_UY = "RR(U,Y)")
ft <- add_header_lines(ft, "Supplementary Table 1. Sensitivity of the promotion effect to unobserved confounding")
ft <- add_footer_lines(ft, c(
  sprintf("Total risk ratio (TRR, %s) = %.3f (95%% CI %.3f to %.3f, %s method). E-value = %.2f; E-value for the CI limit closest to 1 = %.2f.",
          toupper(rep$source), rep$TRR, rep$TRR_ci_low, rep$TRR_ci_high, rep$ci_method, rep$e_value, rep$e_value_ci),
  "Benchmarks: each measured confounder in turn treated as the hidden U, with RR(D,U) and RR(U,Y) estimated conditional on the other confounders (5-fold cross-fitted xgboost, predictions averaged over the sample).",
  "Adjusted TRR lower bound = TRR x (RR(D,U) + RR(U,Y) - 1) / (RR(D,U) x RR(U,Y)); a bound of 1 or below means a hidden confounder of that strength could explain the effect away.",
  sprintf("n = %s customers; xgboost settings: %s.", format(bench$n_benchmark[1], big.mark = ","), bench$xgb_settings[1]),
  "* A category has fewer than 3,000 customers or under 1% of rows, or an average predicted probability is near 0: the ratios for this row are unstable."))
ft <- theme_booktabs(ft)
ft <- padding(ft, padding.top = 2, padding.bottom = 2, part = "all")
ft <- font(ft, fontname = "Times New Roman", part = "all")
ft <- fontsize(ft, size = 10, part = "all")
ft <- align(ft, j = 3:7, align = "center", part = "all")
ft <- autofit(ft)
save_as_docx(ft, path = file.path(PAPER_DIR, "supp_table1_sensitivity.docx"))
cat("Saved paper/supp_table1_sensitivity.docx\n")
