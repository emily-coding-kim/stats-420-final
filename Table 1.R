# =============================================================================
# table1_sample.R
# Table 1: analytic sample by treatment group (promoted vs not promoted).
# Needs : Clean Fingerhut Data 20261210/analysis_data.rds   (03_build_analysis_data.R)
# Writes: paper/table1_sample.docx (Word) and paper/table1_sample.csv
# Packages: data.table, flextable, officer
# =============================================================================
library(data.table)
library(flextable)
source("00 Load Data.R")   # paths and data loaders

an <- get_clean("analysis", "analysis_data.rds")
Y_DAYS <- readRDS(file.path(OUT_DIR, "design_checks.rds"))$settings$Y_FROM_APPROVAL

# ---- Readable labels ---------------------------------------------------------
label_of <- function(v) {
  if (v == "promo_before_approval") return("Promotion before approval")
  if (v == "promo_before_apply")    return("Promotion before applying")
  if (grepl("^contact_", v)) return(paste0("Contact: ", gsub("[._]", " ", sub("^contact_", "", v))))
  if (grepl("^eng_", v))     return(paste0("Engagement: ", gsub("[._]", " ", sub("^eng_", "", v))))
  v
}
group_of <- function(v) {
  if (v %in% c("promo_before_approval", "promo_before_apply")) return("Prior promotion")
  if (grepl("^contact_", v)) return("Method of contact (events before time zero)")
  if (grepl("^eng_", v))     return("Engagement (events before time zero)")
  "Other"
}

# ---- One row per characteristic ----------------------------------------------
smd <- function(a, b) {
  s <- sqrt((var(a) + var(b)) / 2)
  if (is.na(s) || s == 0) return(0)
  (mean(a) - mean(b)) / s
}
row_for <- function(values, label, group, binary = FALSE) {
  t1 <- values[an$D == 1]; t0 <- values[an$D == 0]
  f <- if (binary) function(z) sprintf("%s (%.1f%%)", format(sum(z), big.mark = ","), 100 * mean(z))
  else        function(z) sprintf("%.2f (%.2f)", mean(z), sd(z))
  data.table(group = group, characteristic = label, overall = f(values),
             promoted = f(t1), not_promoted = f(t0), smd = sprintf("%.2f", smd(t1, t0)))
}

# True yes/no variables are shown as n (%); every other confounder is a count,
# shown as mean (SD) -- even if it happens to take only the values 0 and 1.
binary_vars <- c("promo_before_approval", "promo_before_apply")

cov_cols <- setdiff(names(an), c("jid", "D", "Y", "month", "year", "time_days"))
tab <- rbindlist(lapply(cov_cols, function(v)
  row_for(an[[v]], label_of(v), group_of(v), binary = v %in% binary_vars)))
tab <- tab[order(match(group, c("Prior promotion",
                                "Method of contact (events before time zero)",
                                "Engagement (events before time zero)", "Other")))]

# Season of time zero (from month), shown as four categories
if ("month" %in% names(an)) {
  season <- c("Winter (Dec-Feb)", "Spring (Mar-May)", "Summer (Jun-Aug)", "Fall (Sep-Nov)")[
    c(1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4, 1)[an$month]]
  tab <- rbind(tab, rbindlist(lapply(unique(sort(season)), function(s)
    row_for(as.integer(season == s), s, "Season of time zero", binary = TRUE))))
}

# Outcome (unadjusted) last
tab <- rbind(tab, row_for(an$Y, paste0("Order shipped within ", Y_DAYS, " days (unadjusted)"),
                          "Outcome", binary = TRUE))

fwrite(tab, file.path(PAPER_DIR, "table1_sample.csv"))

# ---- Word table ----------------------------------------------------------------
n1 <- format(sum(an$D == 1), big.mark = ","); n0 <- format(sum(an$D == 0), big.mark = ",")
nA <- format(nrow(an), big.mark = ",")
ft <- as_grouped_data(as.data.frame(tab), groups = "group")
ft <- as_flextable(ft, hide_grouplabel = TRUE)
ft <- set_header_labels(ft, characteristic = "Characteristic",
                        overall = paste0("Overall\n(n = ", nA, ")"),
                        promoted = paste0("Promoted\n(n = ", n1, ")"),
                        not_promoted = paste0("Not promoted\n(n = ", n0, ")"),
                        smd = "SMD")
ft <- bold(ft, i = ~ !is.na(group), bold = TRUE)
ft <- add_header_lines(ft, "Table 1. Characteristics of the analytic sample by treatment group")
ft <- add_footer_lines(ft, paste(
  "Event counts: mean (SD); yes/no characteristics: n (%).",
  "SMD = standardized mean difference (promoted minus not promoted, divided by the pooled SD);",
  "|SMD| > 0.1 indicates a meaningful imbalance before adjustment.",
  "All characteristics are measured strictly before time zero."))
ft <- theme_booktabs(ft)
ft <- padding(ft, padding.top = 2, padding.bottom = 2, part = "all")
ft <- font(ft, fontname = "Times New Roman", part = "all")
ft <- fontsize(ft, size = 10, part = "all")
ft <- align(ft, j = c("overall", "promoted", "not_promoted", "smd"), align = "center", part = "all")
ft <- autofit(ft)
save_as_docx(ft, path = file.path(PAPER_DIR, "table1_sample.docx"))
cat("Saved paper/table1_sample.docx\n")