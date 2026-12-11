# =============================================================================
# 03_build_analysis_data.R
# Builds the one-row-per-customer analysis table for DML:
#   D = treatment (1 = promotion in the treatment window, 0 = not)
#   Y = outcome   (1 = order shipped within Y_FROM_APPROVAL days of approval, 0 = not)
#   X = confounders = every other column except jid, all measured STRICTLY
#       BEFORE time zero
# (X_DAYS and Y_FROM_APPROVAL below are window LENGTHS, not these variables.)
#
# Design:
#   Population : approved customers (first journey each, from 01_clean_events.R)
#                with no first purchase and no shipment by time zero, and with
#                the full outcome window observed
#   Time zero  : approval + D_DAYS
#   Treatment  : a promotion in (time zero, time zero + X_DAYS], before the
#                first purchase (milestone 2)
#   Outcome    : order shipped within Y_FROM_APPROVAL days of approval
#
# Confounders:
#   1. Promotion before applying   promo_before_approval (0/1)
#   2. Method of contact           contact_<event>: count of each event type in
#                                  the Discover / Prospecting stages
#   3. Time (seasonality)          month (1-12); see TIME_ADJUST
#   4. Engagement                  eng_<event>: count of each engagement event
#
# Input : Clean Fingerhut Data 20261210/events_clean.rds (01_clean_events.R), data/event_definitions.csv
# Output: Clean Fingerhut Data 20261210/analysis_data.rds / .csv   analysis table (D, Y, confounders)
#         Clean Fingerhut Data 20261210/eligibility_counts.csv     customers left after each step
#         Clean Fingerhut Data 20261210/analysis_key.rds           key dates per customer
#         Clean Fingerhut Data 20261210/design_checks.rds          settings + checks (used by the figures)
# Uses data.table + base R only.
# =============================================================================

library(data.table)
source("00 Load Data.R")   # paths and data loaders

# ---- Settings ---------------------------------------------------------------
D_DAYS          <- 0    # days after approval before the clock starts (time zero)
X_DAYS          <- 7    # treatment window length (days)
Y_FROM_APPROVAL <- 60   # outcome: shipped within this many days of approval

TIME_ADJUST <- "month"

# Names as they appear in the data -- CHECK THESE
CONTACT_STAGES    <- c("Discover", "Prospecting")          # method of contact
ENGAGEMENT_EVENTS <- c("begin_checkout", "browse_products",
                       "campaign_click", "campaignemail_clicked")
MARKETING_STAGE   <- "Campaign Clicked"   # stage for campaign_email_clicked
# (missing from the dictionary)
PROMO           <- "promotion_created"
SHIPPED         <- "order_shipped"
APPROVED_EVENTS <- c("application_phone_approved", "application_web_approved")   # same as in 01_clean_events.R
APPLY_MS        <- 1                           # milestone number of "apply for credit"
PURCHASE_MS     <- 2                           # milestone number of "first purchase"

# Most recent cleaned events (df_clean). Not edited in place: the first change is a merge.
ev <- get_clean("df_clean", "events_clean.rds", copy = FALSE)

# =============================================================================
# 0. ADD STAGE AND MILESTONE FROM THE DATA DICTIONARY
# =============================================================================
dict <- fread(DICT_PATH)
setnames(dict, old = c("event_definition_id", "milestone_number"),
         new = c("ed_id", "milestone"))
dict <- unique(dict[, .(ed_id, stage, milestone)])
dict[, milestone := as.numeric(milestone)]

# Two events are missing from the dictionary: add them by hand
manual <- unique(ev[event_name %in% c(PROMO, "campaignemail_clicked"), .(ed_id, event_name)])
manual[, stage := ifelse(event_name == PROMO, "promotion", MARKETING_STAGE)]
manual[, milestone := NA_real_]
dict_full <- rbind(dict, manual[!ed_id %in% dict$ed_id, .(ed_id, stage, milestone)])

ev <- merge(ev, dict_full, by = "ed_id", all.x = TRUE)
stopifnot(sum(is.na(ev$stage)) == 0)          # every event must have a stage

ev[, jid := account_id]                       # one journey per customer after cleaning
setorder(ev, jid, event_timestamp, step)
data_end <- max(ev$event_timestamp)

# Stop early if a name in the settings does not match the data
bad_stages <- setdiff(CONTACT_STAGES, unique(ev$stage))
bad_events <- setdiff(ENGAGEMENT_EVENTS, unique(ev$event_name))
if (length(bad_stages) > 0 || length(bad_events) > 0) {
  stop("Not found in the data. Stages: ", paste(bad_stages, collapse = ", "),
       " | Events: ", paste(bad_events, collapse = ", "),
       ". Check unique(ev$stage) and unique(ev$event_name).")
}

# =============================================================================
# 1. KEY TIMES PER JOURNEY
# =============================================================================
key <- ev[event_name %in% APPROVED_EVENTS, .(appr_time = min(event_timestamp)), by = jid]
key <- merge(key, ev[milestone == PURCHASE_MS, .(purch_time = min(event_timestamp)), by = jid],
             by = "jid", all.x = TRUE)
key <- merge(key, ev[event_name == SHIPPED, .(ship_time = min(event_timestamp)), by = jid],
             by = "jid", all.x = TRUE)
key <- merge(key, ev[milestone == APPLY_MS, .(apply_time = min(event_timestamp)), by = jid],
             by = "jid", all.x = TRUE)

day <- 86400
key[, t0         := appr_time + D_DAYS * day]               # time zero
key[, window_end := t0 + X_DAYS * day]                      # end of treatment window
key[, follow_end := appr_time + Y_FROM_APPROVAL * day]      # end of outcome window
stopifnot(all(key$follow_end > key$window_end))            # window must fit inside

# =============================================================================
# 2. ELIGIBILITY (logged for the flowchart)
# =============================================================================
n_events <- function() nrow(ev[jid %in% key$jid])      # events in the remaining journeys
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
# =============================================================================
# 3. TREATMENT (D) AND OUTCOME (Y)
# =============================================================================
promos <- merge(ev[event_name == PROMO, .(jid, promo_time = event_timestamp)],
                key[, .(jid, t0, window_end, purch_time)], by = "jid")

treated_ids <- promos[promo_time > t0 & promo_time <= window_end &
                        (is.na(purch_time) | promo_time < purch_time), unique(jid)]

key[, D := as.integer(jid %in% treated_ids)]
key[, Y := as.integer(!is.na(ship_time) & ship_time <= follow_end)]

mean(key$D)                                   # treated share
# Customers and events by treatment group (for the flowchart)
treat_counts <- merge(ev[jid %in% key$jid, .N, by = jid], key[, .(jid, D)], by = "jid")[
  , .(customers = .N, events = sum(N)), by = D]
# Untreated customers who bought inside the window (leftover fast-buyer bias)
mean(key$D == 0 & !is.na(key$purch_time) & key$purch_time <= key$window_end)

# =============================================================================
# 4. CONFOUNDERS: EVENTS STRICTLY BEFORE TIME ZERO
# =============================================================================
# Treatment starts strictly after time zero, so confounders and treatment
# never overlap. Events logged at exactly time zero are left out of both.
ev_t0 <- merge(ev, key[, .(jid, t0)], by = "jid")
pre   <- ev_t0[event_timestamp < t0]

t0_ties <- ev_t0[event_timestamp == t0, .N, by = event_name][order(-N)]
t0_ties                                       # events at exactly time zero
rm(ev_t0)

analysis <- key[, .(jid, D, Y, t0, appr_time)]

# ---- 1. Promotion before approval --------------------------------------------
# Milestone 1 in this data is the approval itself (application_web_approved /
# application_phone_approved), so prior promotions are measured against the
# approval time. Approval is always before time zero.
pr <- merge(ev[event_name == PROMO, .(jid, promo_time = event_timestamp)],
            analysis[, .(jid, appr_time)], by = "jid")
promo_before_approval_ids <- pr[promo_time < appr_time, unique(jid)]
analysis[, promo_before_approval := as.integer(jid %in% promo_before_approval_ids)]
mean(analysis$promo_before_approval)          # share promoted before approval (should be > 0)

# Helper: count each event type (one column per event)
count_events <- function(rows, prefix) {
  if (nrow(rows) == 0) return(NULL)
  w <- dcast(rows[, .N, by = .(jid, event_name)], jid ~ event_name,
             value.var = "N", fill = 0)
  setnames(w, setdiff(names(w), "jid"),
           paste0(prefix, make.names(setdiff(names(w), "jid"))))
  w
}

# ---- 2. Method of contact: event types in the contact stages ----------------
#      (engagement events are left out here so they are not counted twice)
contact <- count_events(pre[stage %in% CONTACT_STAGES &
                              !event_name %in% c(ENGAGEMENT_EVENTS, PROMO)], "contact_")

# ---- 4. Engagement -------------------------------------------------------------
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

# ---- 3. Time ------------------------------------------------------------------
# Month is one number 1-12: tree models split it however they need; the GLM in
# script 04 uses factor(month) so it is not treated as a straight-line trend.
stopifnot(TIME_ADJUST %in% c("month", "month_year", "time_days"))
if (TIME_ADJUST %in% c("month", "month_year")) analysis[, month := as.integer(format(t0, "%m"))]
if (TIME_ADJUST == "month_year") analysis[, year := as.integer(format(t0, "%Y"))]
if (TIME_ADJUST == "time_days")  analysis[, time_days := as.numeric(as.Date(t0) - as.Date("2021-01-01"))]

analysis[, c("t0", "appr_time") := NULL]

# Which event types ended up in the contact columns, and the final columns
print(grep("^contact_", names(analysis), value = TRUE))
print(names(analysis))

# =============================================================================
# 5. QUICK LOOK (descriptive only, NOT causal)
# =============================================================================
nrow(analysis)
table(D = analysis$D, Y = analysis$Y)
analysis[, .(n = .N, share_shipped = mean(Y)), by = D]

# =============================================================================
# 6. SAVE
# =============================================================================
saveRDS(analysis, file.path(OUT_DIR, "analysis_data.rds"))
fwrite(analysis, file.path(OUT_DIR, "analysis_data.csv"))
fwrite(elig_log, file.path(OUT_DIR, "eligibility_counts.csv"))
fwrite(treat_counts, file.path(OUT_DIR, "treatment_counts.csv"))
# Key dates per customer and design checks (used by the figure scripts)
saveRDS(key[, .(jid, appr_time, t0, window_end, follow_end, purch_time, ship_time, D, Y)], file.path(OUT_DIR, "analysis_key.rds"))
saveRDS(list(t0_ties  = t0_ties,
             data_end = data_end,
             settings = list(D_DAYS = D_DAYS, X_DAYS = X_DAYS,
                             Y_FROM_APPROVAL = Y_FROM_APPROVAL, TIME_ADJUST = TIME_ADJUST)), file.path(OUT_DIR, "design_checks.rds"))
cat("Saved Clean Fingerhut Data 20261210/analysis_data.rds, eligibility_counts.csv, analysis_key.rds, design_checks.rds\n")