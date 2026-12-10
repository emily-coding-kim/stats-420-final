# =============================================================================
# 03_build_analysis_data.R
# Builds the one-row-per-customer analysis table for DML:
#   D = treatment (1 = promotion in the treatment window, 0 = not)
#   Y = outcome   (1 = order shipped by the end of the outcome window, 0 = not)
#   X = confounders = every other column except jid, all measured BEFORE time zero
# (X_DAYS and Y_FROM_APPROVAL below are window LENGTHS, not these variables.)
#
# Design:
#   Population : approved customers with no first purchase and no shipment
#                by time zero, and with the full outcome window observed
#   Time zero  : approval + D_DAYS (D_DAYS = 0: time zero is the approval)
#   Treatment  : a promotion in (time zero, time zero + X_DAYS], before the
#                first purchase (milestone 2)
#   Outcome    : order shipped within Y_FROM_APPROVAL days of approval
#   Covariates : built ONLY from events at or before time zero, the same
#                cut-off for treated and untreated customers
#
# Uses the output of 01_clean_events.R. data.table + base R only.
# =============================================================================

library(data.table)

# ---- Settings ---------------------------------------------------------------
D_DAYS <- 0          # days after approval before the clock starts
# (0 = your design; rerun with 3 as a robustness check)
X_DAYS <- 7          # treatment window length
Y_FROM_APPROVAL <- 60   # outcome: shipped within this many days of approval

# Which confounders to build:
#   "reduced" = the team's chosen set (section 4R)
#   "full"    = the larger set (section 4), useful as a robustness check
CONFOUNDER_SET <- "reduced"

# Stage names as they appear in the data dictionary (placeholders: check them)
STAGE_FIRST_PURCHASE <- "First Purchase"
STAGE_DISCOVER       <- "Discover"
STAGE_PROSPECTING    <- "Prospecting"

PROMO           <- "promotion_created"
SHIPPED         <- "order_shipped"
APPROVED_EVENTS <- c("application_web_approved", "application_phone_approved")   # same as in 01_clean_events.R
PURCHASE_MS     <- 2                           # milestone number of "first purchase"
APPLY_MS        <- 1                           # milestone number of "apply for credit"

ev       <- readRDS("Clean Fingerhut Data/events_clean.rds")

# ---- Add stage and milestone (same as in 02_promotion_timeline.R) -----------
dict <- fread("event-definitions.csv")
setnames(dict, old = c("event_definition_id", "milestone_number"),
         new = c("ed_id", "milestone"))
dict <- unique(dict[, .(ed_id, stage, milestone)])
dict[, milestone := as.numeric(milestone)]

manual <- unique(ev[event_name %in% c(PROMO, "campaignemail_clicked"), .(ed_id, event_name)])
manual[, stage := ifelse(event_name == PROMO, "promotion", "campaign")]
manual[, milestone := NA_real_]
dict_full <- rbind(dict, manual[!ed_id %in% dict$ed_id, .(ed_id, stage, milestone)])

ev <- merge(ev, dict_full, by = "ed_id", all.x = TRUE)
stopifnot(sum(is.na(ev$stage)) == 0)

ev[, jid := account_id]                       # one journey per customer after cleaning
setorder(ev, jid, event_timestamp, step)
data_end <- max(ev$event_timestamp)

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
key <- merge(key, ev[, .(journey_start = min(event_timestamp)), by = jid], by = "jid")

day <- 86400
key[, t0         := appr_time + D_DAYS * day]               # time zero
key[, window_end := t0 + X_DAYS * day]                      # end of treatment window
key[, follow_end := appr_time + Y_FROM_APPROVAL * day]      # end of outcome window
stopifnot(all(key$follow_end > key$window_end))            # window must fit inside

# =============================================================================
# 2. ELIGIBILITY (logged for the report)
# =============================================================================
elig_log <- data.table(step = "Approved customers", n = nrow(key))

key <- key[is.na(purch_time) | purch_time > t0]
elig_log <- rbind(elig_log, data.table(step = "No first purchase by time zero", n = nrow(key)))

key <- key[is.na(ship_time) | ship_time > t0]
elig_log <- rbind(elig_log, data.table(step = "Not shipped by time zero", n = nrow(key)))

key <- key[follow_end <= data_end]
elig_log <- rbind(elig_log, data.table(step = "Full follow-up observed", n = nrow(key)))
elig_log

# =============================================================================
# 3. TREATMENT AND OUTCOME
# =============================================================================
promos <- merge(ev[event_name == PROMO, .(jid, promo_time = event_timestamp)],
                key[, .(jid, t0, window_end, purch_time)], by = "jid")

treated_ids <- promos[promo_time > t0 & promo_time <= window_end &
                        (is.na(purch_time) | promo_time < purch_time), unique(jid)]

key[, D := as.integer(jid %in% treated_ids)]
key[, Y := as.integer(!is.na(ship_time) & ship_time <= follow_end)]

mean(key$D)                                   # treated share
# Untreated customers who bought inside the window (leftover fast-buyer bias)
mean(key$D == 0 & !is.na(key$purch_time) & key$purch_time <= key$window_end)

# =============================================================================
# 4. CONFOUNDERS: ONLY EVENTS AT OR BEFORE TIME ZERO
# =============================================================================
pre <- merge(ev, key[, .(jid, t0)], by = "jid")[event_timestamp <= t0]

# ---- 4a. Counts of each event type (excluding promotions, handled below) ----
cnt <- dcast(pre[event_name != PROMO, .N, by = .(jid, event_name)],
             jid ~ event_name, value.var = "N", fill = 0)
setnames(cnt, setdiff(names(cnt), "jid"),
         paste0("n_", make.names(setdiff(names(cnt), "jid"))))

# ---- 4b. Overall activity and recency ---------------------------------------
act <- pre[, .(n_events_total = .N,
               n_active_days  = length(unique(as.Date(event_timestamp))),
               last_event     = max(event_timestamp)),
           by = jid]

# ---- 4c. Last stage before time zero, and first event (acquisition) ---------
last_stage  <- pre[, .(last_stage  = stage[.N]),      by = jid]
first_event <- pre[, .(first_event = event_name[1]),  by = jid]

# ---- 4d. Promotions before time zero ----------------------------------------
pp <- pre[event_name == PROMO, .(n_promos_before = .N,
                                 last_promo      = max(event_timestamp)), by = jid]

# ---- Combine ----------------------------------------------------------------
covars <- key[, .(jid, D, Y, t0, appr_time, apply_time, journey_start)]
for (tab in list(cnt, act, last_stage, first_event, pp)) {
  covars <- merge(covars, tab, by = "jid", all.x = TRUE)
}

# Timing variables (days). An application recorded after time zero is future
# information, so it is treated as missing.
covars[!is.na(apply_time) & apply_time > t0, apply_time := NA]
covars[, days_since_last_event := as.numeric(difftime(t0, last_event, units = "days"))]
covars[, days_start_to_apply   := as.numeric(difftime(apply_time, journey_start, units = "days"))]
covars[, days_apply_to_approve := as.numeric(difftime(appr_time, apply_time, units = "days"))]

# Missing application time: flag it and fill with -1 (learners need no NAs)
covars[, apply_missing := as.integer(is.na(apply_time))]
covars[is.na(days_start_to_apply),   days_start_to_apply   := -1]
covars[is.na(days_apply_to_approve), days_apply_to_approve := -1]
mean(covars$apply_missing)            # should be small; investigate if not

covars[is.na(n_promos_before), n_promos_before := 0]
covars[, any_promo_before := as.integer(n_promos_before > 0)]
covars[, days_since_last_promo := as.numeric(difftime(t0, last_promo, units = "days"))]
covars[is.na(days_since_last_promo), days_since_last_promo := 999]   # never promoted (flagged above)

# Calendar variables at time zero
covars[, year    := as.integer(format(t0, "%Y"))]
covars[, month   := factor(format(t0, "%m"))]
covars[, weekday := factor(weekdays(t0))]
covars[, holiday_season := as.integer(format(t0, "%m") %in% c("11", "12"))]

# Fill missing counts with 0
count_cols <- grep("^n_", names(covars), value = TRUE)
for (col in count_cols) set(covars, which(is.na(covars[[col]])), col, 0)

# Drop helper date-time columns
covars[, c("t0", "appr_time", "apply_time", "journey_start", "last_event", "last_promo") := NULL]

# ---- Categorical variables to 0/1 columns (DML learners need numbers) -------
make_dummies <- function(x, prefix) {
  x <- factor(ifelse(is.na(x), "none", as.character(x)))
  if (nlevels(x) < 2) return(NULL)                 # no variation: nothing to add
  m <- model.matrix(~ x - 1)
  colnames(m) <- make.names(paste0(prefix, levels(x)))
  as.data.table(m)
}
dummies <- list(make_dummies(covars$last_stage,  "last_stage_"),
                make_dummies(covars$first_event, "first_event_"),
                make_dummies(covars$month,       "month_"),
                make_dummies(covars$weekday,     "weekday_"))
analysis <- cbind(covars[, !c("last_stage", "first_event", "month", "weekday")],
                  do.call(cbind, dummies[!sapply(dummies, is.null)]))

# Remove columns with no variation (e.g. an event nobody had before time zero)
no_var <- names(analysis)[sapply(analysis, function(x) length(unique(x)) < 2)]
no_var <- setdiff(no_var, c("D", "Y"))
if (length(no_var) > 0) analysis[, (no_var) := NULL]

# Any missing values left? (e.g. days_start_to_apply if apply event missing)
colSums(is.na(analysis))[colSums(is.na(analysis)) > 0]

# =============================================================================
# 4R. REDUCED CONFOUNDER SET (used when CONFOUNDER_SET == "reduced")
# =============================================================================
# Every variable uses the SAME cut-off for everyone: time zero. Counting
# "before the promotion" would only work for treated customers (untreated have
# no promotion time) and would make the covariates partly define the treatment.
if (CONFOUNDER_SET == "reduced") {
  
  stages_needed <- c(STAGE_FIRST_PURCHASE, STAGE_DISCOVER, STAGE_PROSPECTING)
  missing_stages <- setdiff(stages_needed, unique(ev$stage))
  if (length(missing_stages) > 0) {
    stop("Stage name(s) not found in the data: ", paste(missing_stages, collapse = ", "),
         ". Check unique(ev$stage) and update the settings.")
  }
  
  red <- key[, .(jid, D, Y, t0, apply_time)]
  red[!is.na(apply_time) & apply_time > t0, apply_time := NA]   # no future info
  
  # 1. Promotion before applying
  pr <- merge(ev[event_name == PROMO, .(jid, promo_time = event_timestamp)],
              red[, .(jid, apply_time)], by = "jid")
  promo_before_apply_ids <- pr[!is.na(apply_time) & promo_time < apply_time, unique(jid)]
  red[, promo_before_apply := as.integer(jid %in% promo_before_apply_ids)]
  
  # 2-4. Number of events in each stage up to time zero (ALL events in the stage)
  stage_counts <- pre[stage %in% stages_needed, .N, by = .(jid, stage)]
  stage_counts <- dcast(stage_counts, jid ~ stage, value.var = "N", fill = 0)
  red <- merge(red, stage_counts, by = "jid", all.x = TRUE)
  setnames(red, c(STAGE_FIRST_PURCHASE, STAGE_DISCOVER, STAGE_PROSPECTING),
           c("n_first_purchase_stage", "n_discover_stage", "n_prospecting_stage"),
           skip_absent = TRUE)
  for (col in c("n_first_purchase_stage", "n_discover_stage", "n_prospecting_stage")) {
    if (!col %in% names(red)) red[, (col) := 0]
    set(red, which(is.na(red[[col]])), col, 0)
  }
  
  # 5. Days between applying and time zero
  red[, days_apply_to_t0 := as.numeric(difftime(t0, apply_time, units = "days"))]
  red[, apply_missing := as.integer(is.na(apply_time))]
  red[is.na(days_apply_to_t0), days_apply_to_t0 := -1]
  mean(red$apply_missing)            # should be small; investigate if not
  
  # 6. Month of time zero (as 0/1 columns)
  red[, month := factor(format(t0, "%m"))]
  month_dummies <- make_dummies(red$month, "month_")
  
  red[, c("t0", "apply_time", "month") := NULL]
  if (sum(red$apply_missing) == 0) red[, apply_missing := NULL]
  analysis <- if (is.null(month_dummies)) red else cbind(red, month_dummies)
  
  print(names(analysis))
}

# =============================================================================
# 5. QUICK LOOK (descriptive only, NOT causal)
# =============================================================================
nrow(analysis)
table(D = analysis$D, Y = analysis$Y)
analysis[, .(n = .N, share_shipped = mean(Y)), by = D]

# =============================================================================
# 6. SAVE
# =============================================================================
#saveRDS(analysis, "output/analysis_data.rds")
#fwrite(analysis,  "output/analysis_data.csv")
#fwrite(elig_log,  "output/eligibility_counts.csv")