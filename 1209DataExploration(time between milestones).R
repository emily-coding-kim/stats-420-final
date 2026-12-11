library(data.table)
source("00 Load Data.R")   # paths and data loaders

PROMO           <- "promotion_created"
APPROVED_EVENTS <- c("application_phone_approved", "application_web_approved")

# Most recent cleaned events, with milestone from the data dictionary
dict <- fread(DICT_PATH)
setnames(dict, old = c("event_definition_id", "milestone_number"), new = c("ed_id", "milestone"))
dict <- unique(dict[, .(ed_id, milestone)])
dict[, milestone := as.numeric(milestone)]
ev <- merge(get_clean("df_clean", "events_clean.rds", copy = FALSE), dict, by = "ed_id", all.x = TRUE)
ev[, jid := account_id]                       # one journey per customer after cleaning

# approval time and first-purchase time per journey
appr  <- ev[event_name %in% APPROVED_EVENTS, .(appr_time = min(event_timestamp)), by = jid]
purch <- ev[milestone == 2, .(purch_time = min(event_timestamp)), by = jid]
promo <- ev[event_name == PROMO, .(promo_time = min(event_timestamp)), by = jid]   # first promotion

tz <- merge(appr, purch, by = "jid", all.x = TRUE)
tz <- merge(tz,  promo, by = "jid", all.x = TRUE)
tz[, days_to_promo := as.numeric(difftime(promo_time, appr_time, units = "days"))]
tz[, days_to_purch := as.numeric(difftime(purch_time, appr_time, units = "days"))]

# 1. first promotion before / at / after approval
table(cut(tz$days_to_promo, c(-Inf, -1e-9, 1e-9, Inf),
          labels = c("before approval", "same moment", "after approval")), useNA = "ifany")

# 2. share promoted within X days of approval, before first purchase
for (X in c(1, 3, 7, 14)) {
  treated <- tz$days_to_promo > 0 & tz$days_to_promo <= X &
    (is.na(tz$days_to_purch) | tz$days_to_promo < tz$days_to_purch)
  cat("X =", X, " treated share:", round(mean(treated, na.rm = TRUE), 3), "\n")
}

# 3. how fast do customers make a first purchase?
quantile(tz$days_to_purch, c(.1, .25, .5, .75, .9), na.rm = TRUE)

mean(tz$days_to_purch <= 3, na.rm = TRUE)    # share buying within 3 days

###########
d <- 7
tz[, eligible := is.na(days_to_purch) | days_to_purch > d]
mean(tz$eligible)                             # share of approved customers still eligible

el <- tz[eligible == TRUE]
promo_all <- ev[event_name == PROMO, .(jid, promo_time = event_timestamp)]
pa <- merge(promo_all, el[, .(jid, appr_time, days_to_purch)], by = "jid")
pa[, day := as.numeric(difftime(promo_time, appr_time, units = "days"))]

for (X in c(3, 7, 14)) {
  treated_ids <- pa[day > d & day <= d + X &
                      (is.na(days_to_purch) | day < days_to_purch), unique(jid)]
  bought_first <- el[!jid %in% treated_ids & !is.na(days_to_purch) &
                       days_to_purch > d & days_to_purch <= d + X, .N]
  cat("X =", X,
      "| treated share:", round(length(treated_ids) / nrow(el), 3),
      "| untreated who bought inside window:", round(bought_first / nrow(el), 3), "\n")
}

# =============================================================================
# FROM final_EDA.R (Emily's exploratory analysis): APPROVAL -> ORDER / PROMOTION
# =============================================================================
# Sections 9-10 of final_EDA.R, moved here because they continue the timing
# questions above. They run on the cleaned data (one journey per customer, so
# jid replaces the raw (customer_id, account_id) key). Comments marked "raw:"
# give the result on the raw data; the cleaned numbers will differ.

# Time buckets used in both sections
time_bucket <- function(days) cut(days, c(-Inf, 1/24, 1, 7, 30, 90, Inf), right = FALSE,
  labels = c("<1 hour", "1h-1 day", "1-7 days", "7-30 days", "30-90 days", "90+ days"))

# ---- Time from first approval to first order placed -------------------------
# First order placed = milestone 2 (place_order_web / place_order_phone), so
# this reuses days_to_purch from tz above.
appr_order <- tz[!is.na(days_to_purch), .(jid, days = days_to_purch)]
appr_order[, .(journeys = .N, order_before_approval = sum(days < 0))]
summary(appr_order$days)                      # all journeys with both
summary(appr_order[days >= 0, days])          # orders after approval only
appr_order[days >= 0, .N, by = .(bucket = time_bucket(days))][order(bucket)][
  , pct := round(100 * N / sum(N), 1)][]
# raw: 384,135 journeys; mean 37.8 days, median 6.2 days; 1.8% ordered before approval

# ---- Time from first approval to promotion_created --------------------------
# Promotions AFTER the first approval only (tz$days_to_promo above uses the
# first promotion at any time, including before approval)
promo_after <- merge(ev[event_name == PROMO, .(jid, promo_time = event_timestamp)],
                     tz[, .(jid, appr_time)], by = "jid")[promo_time > appr_time]
promo_after[, days := as.numeric(difftime(promo_time, appr_time, units = "days"))]

# First promotion after approval, per journey
first_promo_after <- promo_after[, .(days = min(days)), by = jid]
nrow(first_promo_after)
summary(first_promo_after$days)
first_promo_after[, .N, by = .(bucket = time_bucket(days))][order(bucket)][
  , pct := round(100 * N / sum(N), 1)][]

# Every promotion after approval
summary(promo_after$days)
# raw: first promotion after approval: 1,281,830 journeys, mean 17.5 days, median 5.3 days;
#      all promotions after approval: mean 88.9 days, median 58.4 days
