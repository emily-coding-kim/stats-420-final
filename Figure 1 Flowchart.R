# =============================================================================
# fig1_flowchart.R
# Figure 1: analytic sample, from the raw event log to the final sample,
# split into promoted / not promoted.
# Needs: output/flowchart_counts.csv     (01_clean_events.R)
#        output/eligibility_counts.csv   (03_build_analysis_data.R)
#        output/analysis_data.rds        (03_build_analysis_data.R)
#        output/design_checks.rds        (03_build_analysis_data.R)
# Writes: paper/fig1_flowchart.png, paper/fig1_flowchart_counts.csv
# =============================================================================
library(data.table)
source("00 Load Data.R")   # paths and data loaders
fmt_n <- function(v) format(v, big.mark = ",", scientific = FALSE, trim = TRUE)

flow01 <- fread(file.path(OUT_DIR, "flowchart_counts.csv"))
elig   <- fread(file.path(OUT_DIR, "eligibility_counts.csv"))
an     <- get_clean("analysis", "analysis_data.rds")
S      <- readRDS(file.path(OUT_DIR, "design_checks.rds"))$settings
tc     <- fread(file.path(OUT_DIR, "treatment_counts.csv"))       # customers/events by treatment group

# ---- Combine cleaning steps (01) and eligibility steps (03) ------------------
flow <- data.table(label     = c(flow01$box[1], rep("Remaining", nrow(flow01) - 1)),
                   reason    = flow01$reason,
                   records   = flow01$records,
                   customers = flow01$customers,
                   journeys  = flow01$journeys)
flow[nrow(flow), label := "Cleaned, approved customers (one journey each)"]

elig_reasons <- c(
  "No first purchase by time zero" = paste0("First purchase within ", S$D_DAYS, " days of approval"),
  "Not shipped by time zero"       = paste0("Order shipped within ", S$D_DAYS, " days of approval"),
  "Full follow-up observed"        = paste0("Fewer than ", S$Y_FROM_APPROVAL,
                                            " days of follow-up before the data end"))
for (i in 2:nrow(elig)) {
  # after cleaning each customer has exactly one journey, so journeys = customers
  flow <- rbind(flow, data.table(label = "Remaining", reason = elig_reasons[[elig$step[i]]],
                                 records = elig$events[i], customers = elig$n[i],
                                 journeys = elig$n[i]))
}
flow[nrow(flow), label := "Analytic sample"]
flow[, `:=`(excluded = shift(customers) - customers, excluded_records = shift(records) - records,
            excluded_journeys = shift(journeys) - journeys)]
fwrite(flow, file.path(PAPER_DIR, "fig1_flowchart_counts.csv"))             # all steps, for the appendix

# Steps that excluded nobody are left out of the figure
flow <- flow[is.na(excluded) | excluded > 0 | excluded_journeys > 0 |
               (!is.na(excluded_records) & excluded_records > 0)]
flow[, `:=`(excluded = shift(customers) - customers, excluded_records = shift(records) - records,
            excluded_journeys = shift(journeys) - journeys)]

# ---- Draw ---------------------------------------------------------------------
k <- nrow(flow)
png(file.path(PAPER_DIR, "fig1_flowchart.png"), width = 1700, height = 210 * (k + 1), res = 160)
par(mar = c(0, 0, 0, 0)); plot.new(); plot.window(xlim = c(0, 1), ylim = c(-0.9, k))
for (i in 1:k) {
  y <- k - i + 0.5
  rect(0.03, y - 0.27, 0.50, y + 0.27, col = "grey95")
  text(0.265, y, cex = 0.72,
       paste0(flow$label[i], "\n", fmt_n(flow$customers[i]), " customers | ",
              fmt_n(flow$journeys[i]), " journeys",
              ifelse(is.na(flow$records[i]), "", paste0(" | ", fmt_n(flow$records[i]), " events"))))
  if (i > 1) {
    arrows(0.265, y + 0.73, 0.265, y + 0.27, length = 0.07)
    y_ex <- y + 0.5
    rect(0.56, y_ex - 0.2, 0.98, y_ex + 0.2)
    text(0.77, y_ex, cex = 0.62,
         paste0("Excluded: ", flow$reason[i], "\n", fmt_n(flow$excluded[i]), " customers | ",
                fmt_n(flow$excluded_journeys[i]), " journeys",
                ifelse(is.na(flow$excluded_records[i]), "",
                       paste0(" | ", fmt_n(flow$excluded_records[i]), " events"))))
    arrows(0.265, y_ex, 0.56, y_ex, length = 0.07)
  }
}
arrows(0.265, 0.23, 0.12, -0.45, length = 0.07); arrows(0.265, 0.23, 0.41, -0.45, length = 0.07)
rect(0.01, -0.85, 0.23, -0.45, col = "grey95"); rect(0.30, -0.85, 0.52, -0.45, col = "grey95")
text(0.12, -0.65, paste0("Promoted in window\n", fmt_n(tc[D == 1, customers]), " customers | ",
                         fmt_n(tc[D == 1, events]), " events"), cex = 0.62)
text(0.41, -0.65, paste0("Not promoted\n", fmt_n(tc[D == 0, customers]), " customers | ",
                         fmt_n(tc[D == 0, events]), " events"), cex = 0.62)
invisible(dev.off())
cat("Saved paper/fig1_flowchart.png\n")