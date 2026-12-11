# =============================================================================
# fig4_promotions_time.R
# Figure 4: share of active journeys promoted each day; campaign bursts marked.
# Needs: Clean Fingerhut Data 20261210/events_clean.rds, Clean Fingerhut Data 20261210/journeys.rds   (01_clean_events.R)
# Writes: paper/fig4_promotions_time.png, paper/fig4_burst_days.csv
# =============================================================================
library(data.table)
source("00 Load Data.R")   # paths and data loaders
PROMO           <- "promotion_created"
BLAST_THRESHOLD <- 0.85   # a day is a burst if at least this share of active journeys is promoted

ev       <- get_clean("df_clean", "events_clean.rds", copy = FALSE)   # read only
journeys <- get_clean("journeys_clean", "journeys.rds")

# Journeys promoted per day
promo_daily <- unique(ev[event_name == PROMO, .(account_id, date = as.Date(event_timestamp))])[
  , .(n_promoted = .N), by = date]

# Journeys active per day (started on or before that day, not yet ended)
journeys[, `:=`(start_date = as.Date(start), end_date = as.Date(end))]
days <- data.table(date = seq(min(journeys$start_date), max(journeys$end_date), by = "day"))
days <- merge(days, journeys[, .(n_start = .N), by = .(date = start_date)], by = "date", all.x = TRUE)
days <- merge(days, journeys[, .(n_end = .N),   by = .(date = end_date)],   by = "date", all.x = TRUE)
days <- merge(days, promo_daily, by = "date", all.x = TRUE)
for (v in c("n_start", "n_end", "n_promoted")) set(days, which(is.na(days[[v]])), v, 0)
days[, n_active := cumsum(n_start) - (cumsum(n_end) - n_end)]
days[, share_promoted := ifelse(n_active > 0, n_promoted / n_active, NA)]

bursts <- days[share_promoted >= BLAST_THRESHOLD, .(date, n_active, n_promoted, share_promoted)]
print(bursts)
fwrite(bursts, file.path(PAPER_DIR, "fig4_burst_days.csv"))

png(file.path(PAPER_DIR, "fig4_promotions_time.png"), width = 1700, height = 700, res = 160)
par(mar = c(4, 4.2, 1, 1))
plot(days$date, days$share_promoted, type = "l", col = "grey40", ylim = c(0, 1),
     xlab = "Date", ylab = "Share of active journeys promoted")
abline(h = BLAST_THRESHOLD, lty = 2, col = "grey50")
points(bursts$date, bursts$share_promoted, pch = 19, cex = 0.8)
legend("topleft", c("Daily share", paste0("Burst threshold (", BLAST_THRESHOLD, ")"), "Burst day"),
       lty = c(1, 2, NA), pch = c(NA, NA, 19), col = c("grey40", "grey50", "black"),
       bty = "n", cex = 0.75)
invisible(dev.off())
cat("Saved paper/fig4_promotions_time.png\n")
