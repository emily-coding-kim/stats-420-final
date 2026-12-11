# Builds the one-row-per-customer analysis table (treatment D, outcome Y, confounders measured before time zero).
library(data.table)
source("00 Load Data.R")

# Settings
D_DAYS          <- 0    # days after approval before time zero
X_DAYS          <- 7    # treatment window length (days)
Y_FROM_APPROVAL <- 60   # outcome: shipped within this many days of approval

TIME_ADJUST <- "month"

CONTACT_STAGES    <- c("Discover", "Prospecting")
ENGAGEMENT_EVENTS <- c("begin_checkout", "browse_products",
                       "campaign_click", "campaignemail_clicked")
MARKETING_STAGE   <- "Campaign Clicked"   # stage for campaignemail_clicked (missing from the dictionary)
PROMO           <- "promotion_created"
SHIPPED         <- "order_shipped"
APPROVED_EVENTS <- c("application_phone_approved", "application_web_approved")
APPLY_MS        <- 1                           # milestone number of "apply for credit"
PURCHASE_MS     <- 2                           # milestone number of "first purchase"

ev <- get_clean("df_clean", "events_clean.rds", copy = FALSE)

# Add stage and milestone from the data dictionary
dict <- fread(DICT_PATH)
setnames(dict, old = c("event_definition_id", "milestone_number"),
         new = c("ed_id", "milestone"))
dict <- unique(dict[, .(ed_id, stage, milestone)])
dict[, milestone := as.numeric(milestone)]

# Two events are missing from the dictionary, so add them by hand
manual <- unique(ev[event_name %in% c(PROMO, "campaignemail_clicked"), .(ed_id, event_name)])
manual[, stage := ifelse(event_name == PROMO, "promotion", MARKETING_STAGE)]
manual[, milestone := NA_real_]
dict_full <- rbind(dict, manual[!ed_id %in% dict$ed_id, .(ed_id, stage, milestone)])

ev <- merge(ev, dict_full, by = "ed_id", all.x = TRUE)
stopifnot(sum(is.na(ev$stage)) == 0)

ev[, jid := account_id]                       # one journey per customer after cleaning
setorder(ev, jid, event_timestamp, step)
data_end <- max(ev$event_timestamp)

bad_stages <- setdiff(CONTACT_STAGES, unique(ev$stage))
bad_events <- setdiff(ENGAGEMENT_EVENTS, unique(ev$event_name))
if (length(bad_stages) > 0 || length(bad_events) > 0) {
  stop("Not found in the data. Stages: ", paste(bad_stages, collapse = ", "),
       " | Events: ", paste(bad_events, collapse = ", "),
       ". Check unique(ev$stage) and unique(ev$event_name).")
}

# Key times per journey
key <- ev[event_name %in% APPROVED_EVENTS, .(appr_time = min(event_timestamp)), by = jid]
key <- merge(key, ev[milestone == PURCHASE_MS, .(purch_time = min(event_timestamp)), by = jid],
             by = "jid", all.x = TRUE)
key <- merge(key, ev[event_name == SHIPPED, .(ship_time = min(event_timestamp)), by = jid],
             by = "jid", all.x = TRUE)
key <- merge(key, ev[milestone == APPLY_MS, .(apply_time = min(event_timestamp)), by = jid],
             by = "jid", all.x = TRUE)

day <- 86400
key[, t0         := appr_time + D_DAYS * day]
key[, window_end := t0 + X_DAYS * day]
key[, follow_end := appr_time + Y_FROM_APPROVAL * day]
stopifnot(all(key$follow_end > key$window_end))

# Eligibility (logged for the flowchart)
n_events <- function() nrow(ev[jid %in% key$jid])
elig_log <- data.table(step = "Approved customers", n = nrow(key), events = n_events())

key <- key[is.na(purch_time) | purch_time > t0]
elig_log <- rbind(elig_log, data.table(step = "No first purchase by time zero",
                                       n = nrow(key), events = n_events()))

key <- key[is.na(ship_time) | ship_time > t0]
elig_log <- rbind(elig_log, data.table(step = "Not shipped by time zero",
                                       n = nrow(key), events = n_events()))

key <- key[follow_end <= data_end]
elig_log <- rbind(elig_log, data.table(step = "Full follow-up observed",
                                       n = nrow(key), events = n_events()))

# Treatment (D) and outcome (Y)
promos <- merge(ev[event_name == PROMO, .(jid, promo_time = event_timestamp)],
                key[, .(jid, t0, window_end, purch_time)], by = "jid")

treated_ids <- promos[promo_time > t0 & promo_time <= window_end &
                        (is.na(purch_time) | promo_time < purch_time), unique(jid)]

key[, D := as.integer(jid %in% treated_ids)]
key[, Y := as.integer(!is.na(ship_time) & ship_time <= follow_end)]

mean(key$D)
treat_counts <- merge(ev[jid %in% key$jid, .N, by = jid], key[, .(jid, D)], by = "jid")[
  , .(customers = .N, events = sum(N)), by = D]
# Untreated customers who bought inside the window
mean(key$D == 0 & !is.na(key$purch_time) & key$purch_time <= key$window_end)

# Confounders use events strictly before time zero; events at exactly time zero are left out
ev_t0 <- merge(ev, key[, .(jid, t0)], by = "jid")
pre   <- ev_t0[event_timestamp < t0]

t0_ties <- ev_t0[event_timestamp == t0, .N, by = event_name][order(-N)]
t0_ties
rm(ev_t0)

analysis <- key[, .(jid, D, Y, t0, appr_time)]

# Promotion before approval (milestone 1 in this data is the approval itself)
pr <- merge(ev[event_name == PROMO, .(jid, promo_time = event_timestamp)],
            analysis[, .(jid, appr_time)], by = "jid")
promo_before_approval_ids <- pr[promo_time < appr_time, unique(jid)]
analysis[, promo_before_approval := as.integer(jid %in% promo_before_approval_ids)]
mean(analysis$promo_before_approval)

count_events <- function(rows, prefix) {
  if (nrow(rows) == 0) return(NULL)
  w <- dcast(rows[, .N, by = .(jid, event_name)], jid ~ event_name,
             value.var = "N", fill = 0)
  setnames(w, setdiff(names(w), "jid"),
           paste0(prefix, make.names(setdiff(names(w), "jid"))))
  w
}

# Method of contact (engagement events left out so they are not counted twice)
contact <- count_events(pre[stage %in% CONTACT_STAGES &
                              !event_name %in% c(ENGAGEMENT_EVENTS, PROMO)], "contact_")

# Engagement
engage <- count_events(pre[event_name %in% ENGAGEMENT_EVENTS], "eng_")

for (tab in list(contact, engage)) {
  if (!is.null(tab)) analysis <- merge(analysis, tab, by = "jid", all.x = TRUE)
}
count_cols <- grep("^(contact_|eng_)", names(analysis), value = TRUE)
for (col in count_cols) set(analysis, which(is.na(analysis[[col]])), col, 0)

# Engagement events nobody had before time zero still get a column of 0s
for (e in ENGAGEMENT_EVENTS) {
  col <- paste0("eng_", make.names(e))
  if (!col %in% names(analysis)) analysis[, (col) := 0]
}

# Time: month 1-12 (the GLM uses factor(month))
stopifnot(TIME_ADJUST %in% c("month", "month_year", "time_days"))
if (TIME_ADJUST %in% c("month", "month_year")) analysis[, month := as.integer(format(t0, "%m"))]
if (TIME_ADJUST == "month_year") analysis[, year := as.integer(format(t0, "%Y"))]
if (TIME_ADJUST == "time_days")  analysis[, time_days := as.numeric(as.Date(t0) - as.Date("2021-01-01"))]

analysis[, c("t0", "appr_time") := NULL]

print(grep("^contact_", names(analysis), value = TRUE))
print(names(analysis))

# Quick descriptive look (not causal)
nrow(analysis)
table(D = analysis$D, Y = analysis$Y)
analysis[, .(n = .N, share_shipped = mean(Y)), by = D]

# Save
saveRDS(analysis, file.path(OUT_DIR, "analysis_data.rds"))
fwrite(analysis, file.path(OUT_DIR, "analysis_data.csv"))
fwrite(elig_log, file.path(OUT_DIR, "eligibility_counts.csv"))
fwrite(treat_counts, file.path(OUT_DIR, "treatment_counts.csv"))
saveRDS(key[, .(jid, appr_time, t0, window_end, follow_end, purch_time, ship_time, D, Y)], file.path(OUT_DIR, "analysis_key.rds"))
saveRDS(list(t0_ties  = t0_ties,
             data_end = data_end,
             settings = list(D_DAYS = D_DAYS, X_DAYS = X_DAYS,
                             Y_FROM_APPROVAL = Y_FROM_APPROVAL, TIME_ADJUST = TIME_ADJUST)), file.path(OUT_DIR, "design_checks.rds"))
cat("Saved Clean Fingerhut Data 20261210/analysis_data.rds, eligibility_counts.csv, analysis_key.rds, design_checks.rds\n")
