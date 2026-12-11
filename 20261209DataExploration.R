library(data.table)

source("00 Load Data.R")   # paths and data loaders

# Most recent cleaned data. ev is not edited in place before the merge below.
ev       <- get_clean("df_clean", "events_clean.rds", copy = FALSE)
journeys <- get_clean("journeys_clean", "journeys.rds")

PROMO   <- "promotion_created"
SHIPPED <- "order_shipped"


# ---- Add stage and milestone from the data dictionary -----------------------
# Edit the file name and column names to match your dictionary. The script needs:
#   ed_id     - event ID (to join on; event_name works too if that is the shared column)
#   stage     - the journey stage the event belongs to
#   milestone - a NUMBER giving the milestone's order in the journey (NA if the
#               event is not a milestone)
# The dictionary's placeholder journey ID column is not used.
dict <- fread(DICT_PATH)
 setnames(dict, old = c("event_definition_id", "milestone_number"),
                new = c("ed_id", "milestone"))

# Keep one row per event (guards against duplicating rows in the merge)
dict <- unique(dict[, .(ed_id, stage, milestone)])
dict[, .N, by = ed_id][N > 1]                     # should be empty

# Check the join column has the same type in both tables
class(dict$ed_id)
class(ev$ed_id)

# Events in the data that are missing from the dictionary
unmatched <- ev[!ed_id %in% dict$ed_id, .N, by = .(ed_id, event_name)][order(-N)]
unmatched[, share_of_rows := N / nrow(ev)]
unmatched                                         # expected: promotion_created, campaign_email_clicked

# Add the two missing events by hand:
#  - promotion_created is the treatment (a Fingerhut action, not a customer step),
#    so it gets its own stage and no milestone.
#  - campaign_email_clicked gets the same stage as the other marketing/email
#    events in the dictionary, and no milestone.
manual <- unique(ev[event_name %in% c("promotion_created", "campaignemail_clicked"),
                    .(ed_id, event_name)])
manual[, stage := ifelse(event_name == "promotion_created", "promotion",
                         "campaignemail_clicked")]     # <- stage of similar email events
manual[, milestone := NA]

dict_full <- rbind(dict, manual[, .(ed_id, stage, milestone)])

ev <- merge(ev, dict_full, by = "ed_id", all.x = TRUE)
sum(is.na(ev$stage))                              # should now be 0
ev[, .N, by = .(stage, milestone, event_name)][order(milestone, stage)]

# One integer ID per journey (journey = account_id)
ev[, jid := .GRP, by = account_id]
journeys <- merge(journeys, unique(ev[, .(account_id, jid)]), by = "account_id")
setorder(ev, jid, step)

# =============================================================================
# 1. CALENDAR TIME: is there a period where (almost) everyone got a promotion?
# =============================================================================
ev[, date := as.Date(event_timestamp)]

# Journeys receiving a promotion each day
promo_daily <- ev[event_name == PROMO, .(n_promoted = length(unique(jid))), by = date]

# Journeys "active" each day (started on or before that day, not yet ended)
journeys[, start_date := as.Date(start)]
journeys[, end_date   := as.Date(end)]

days   <- data.table(date = seq(min(journeys$start_date), max(journeys$end_date), by = "day"))
starts <- journeys[, .(n_start = .N), by = .(date = start_date)]
ends   <- journeys[, .(n_end   = .N), by = .(date = end_date)]

days <- merge(days, starts, by = "date", all.x = TRUE)
days <- merge(days, ends,   by = "date", all.x = TRUE)
days <- merge(days, promo_daily, by = "date", all.x = TRUE)
days[is.na(n_start),    n_start := 0]
days[is.na(n_end),      n_end := 0]
days[is.na(n_promoted), n_promoted := 0]

# active on day d = started by d, minus those that ended before d
days[, n_active := cumsum(n_start) - (cumsum(n_end) - n_end)]
days[, share_promoted := n_promoted / n_active]

par(mfrow = c(2, 1))
plot(days$date, days$n_promoted, type = "l",
     xlab = "Date", ylab = "Journeys promoted", main = "Promotions per day")
plot(days$date, days$share_promoted, type = "l",
     xlab = "Date", ylab = "Share of active journeys", main = "Share of active journeys promoted")
par(mfrow = c(1, 1))

days[order(-share_promoted)][1:20]   # the days with the highest promotion share

# =============================================================================
# 2. WITHIN THE JOURNEY: how long after the start do promotions come?
# =============================================================================
ev[, journey_start := min(event_timestamp), by = jid]
ev[, days_since_start := as.numeric(difftime(event_timestamp, journey_start, units = "days"))]

promos      <- ev[event_name == PROMO]
first_promo <- promos[!duplicated(jid)]          # data are sorted, so this is the first

summary(first_promo$days_since_start)
hist(first_promo$days_since_start, breaks = 100,
     xlab = "Days since journey start", main = "Timing of first promotion")
summary(first_promo$step)                        # step number of first promotion

# How many promotions per journey?
table(pmin(journeys$n_promotions, 5))            # 5 = 5 or more
mean(journeys$n_promotions > 0)                  # share of journeys ever promoted

# =============================================================================
# 3. WHAT HAPPENS AROUND A PROMOTION?
# =============================================================================
ev[, prev_event := shift(event_name), by = jid]
ev[, next_event := shift(event_name, type = "lead"), by = jid]
ev[, prev_stage := shift(stage), by = jid]
ev[, prev_time  := shift(event_timestamp), by = jid]
ev[, gap_before_days := as.numeric(difftime(event_timestamp, prev_time, units = "days"))]

promos <- ev[event_name == PROMO]

promos[, .N, by = prev_event][order(-N)]         # event just before a promotion
promos[, .N, by = next_event][order(-N)]         # event just after a promotion
promos[, .N, by = prev_stage][order(-N)]         # stage of the event just before

# Email clicks: before a promotion (possible confounder) or after (part of the
# promotion's effect)? Compare how often each order occurs.
sum(promos$prev_event == "campaignemail_clicked", na.rm = TRUE)   # click just before
sum(promos$next_event == "campaignemail_clicked", na.rm = TRUE)   # click just after

# Inactivity before a promotion: are promotions sent to stalled journeys?
summary(promos$gap_before_days)
hist(pmin(promos$gap_before_days, 60), breaks = 60,
     xlab = "Days since previous event (capped at 60)", main = "Gap before promotion")

# Gaps of more than 60 days INSIDE a journey (customer came back to the account)
mean(ev$gap_before_days > 60, na.rm = TRUE)          # share of events
length(unique(ev[gap_before_days > 60, jid]))         # journeys affected

# ---- 3b. Back-to-back promotions: bursts or real repeats? -------------------
pp <- promos[prev_event == PROMO]
nrow(pp)                                         # promotions directly after another promotion

gap_sec <- pp$gap_before_days * 86400
table(cut(gap_sec, breaks = c(-Inf, 0, 1, 60, 3600, 86400, 7 * 86400, Inf),
          labels = c("0s", "<1s", "<1min", "<1h", "<1day", "<1week", "1week+")))
pp[, .N, by = ed_id]                             # do they share one ed_id?

# ---- 3c. Last NON-promotion event before / first after each promotion -------
# Each promotion gets the number of the last non-promotion event before it.
ev[, np_idx := cumsum(event_name != PROMO), by = jid]

nonpromo <- ev[event_name != PROMO,
               .(jid, np_idx, other_event = event_name, other_stage = stage)]

promos2 <- ev[event_name == PROMO, .(jid, np_idx, event_timestamp)]

# before: same np_idx
promos2 <- merge(promos2,
                 nonpromo[, .(jid, np_idx, before_event = other_event, before_stage = other_stage)],
                 by = c("jid", "np_idx"), all.x = TRUE)
# after: np_idx + 1
promos2[, np_next := np_idx + 1]
promos2 <- merge(promos2,
                 nonpromo[, .(jid, np_next = np_idx, after_event = other_event, after_stage = other_stage)],
                 by = c("jid", "np_next"), all.x = TRUE)

promos2[is.na(before_stage), before_stage := "journey start"]   # no earlier event
promos2[is.na(after_stage),  after_stage  := "journey end"]     # no later event

promos2[, .N, by = before_event][order(-N)]
promos2[, .N, by = before_stage][order(-N)]
promos2[, .N, by = after_event][order(-N)]
promos2[, .N, by = after_stage][order(-N)]

# =============================================================================
# 4. HOW FAR HAD THE JOURNEY GOT BEFORE THE FIRST PROMOTION?
# =============================================================================
# Furthest milestone each promoted journey had reached before its first promotion
ms_events <- ev[!is.na(milestone), .(jid, event_timestamp, milestone)]
ms_events <- merge(ms_events,
                   first_promo[, .(jid, promo_time = event_timestamp)], by = "jid")

furthest <- ms_events[event_timestamp < promo_time,
                      .(milestone_at_promo = max(milestone)), by = jid]
first_promo <- merge(first_promo, furthest, by = "jid", all.x = TRUE)
first_promo[is.na(milestone_at_promo), milestone_at_promo := 0]   # 0 = none reached yet

table(first_promo$milestone_at_promo)
round(prop.table(table(first_promo$milestone_at_promo)), 3)

# For comparison: furthest milestone ever reached, promoted vs never promoted.
# A milestone where nearly every journey is promoted (or none is) leaves
# little room for a comparison there.
furthest_ever <- ev[!is.na(milestone), .(max_milestone = max(milestone)), by = jid]
journeys <- merge(journeys, furthest_ever, by = "jid", all.x = TRUE)
journeys[is.na(max_milestone), max_milestone := 0]
table(journeys$max_milestone, promoted = journeys$n_promotions > 0)

# =============================================================================
# 5. PROMOTIONS AFTER THE OUTCOME (should not count as treatment)
# =============================================================================
ship_time <- ev[event_name == SHIPPED, .(ship_time = min(event_timestamp)), by = jid]
promos    <- merge(promos, ship_time, by = "jid", all.x = TRUE)

sum(!is.na(promos$ship_time) & promos$event_timestamp > promos$ship_time)   # count
mean(!is.na(promos$ship_time) & promos$event_timestamp > promos$ship_time)  # share

# =============================================================================
# 6. PROMOTION BEFORE OR AFTER APPLYING FOR CREDIT?
# =============================================================================
# Choose which events count as "applied". Option A takes every event in the
# application stage; option B lists the submission event(s) yourself.
APPLY_EVENTS <- unique(ev[stage == "Apply for Credit", event_name])   # option A
# APPLY_EVENTS <- c("application_submitted")                                # option B
APPLY_EVENTS

apply_time <- ev[event_name %in% APPLY_EVENTS,
                 .(apply_time = min(event_timestamp)), by = jid]

# Each promotion
promo_apply <- merge(ev[event_name == PROMO, .(jid, event_timestamp)],
                     apply_time, by = "jid", all.x = TRUE)

promo_apply[, timing := ifelse(is.na(apply_time), "never applied",
                               ifelse(event_timestamp <  apply_time, "before applying",
                                      ifelse(event_timestamp == apply_time, "same time",
                                             "after applying")))]
table(promo_apply$timing)

# Distance from the application (negative = before)
promo_apply[, days_from_apply := as.numeric(difftime(event_timestamp, apply_time, units = "days"))]
summary(promo_apply$days_from_apply)
hist(promo_apply$days_from_apply, breaks = 100,
     xlab = "Days relative to application", main = "Promotion timing vs. application")

# Each promoted journey
journey_timing <- promo_apply[, .(any_before = any(timing == "before applying"),
                                  any_after  = any(timing == "after applying"),
                                  applied    = !all(timing == "never applied")),
                              by = jid]
journey_timing[, type := ifelse(!applied, "promoted, never applied",
                                ifelse(any_before & any_after, "before and after",
                                       ifelse(any_before, "only before",
                                              ifelse(any_after,  "only after", "same time only"))))]
table(journey_timing$type)

# Outcome by type (descriptive only, NOT a causal comparison)
journey_timing <- merge(journey_timing, journeys[, .(jid, outcome)], by = "jid")
round(prop.table(table(journey_timing$type, journey_timing$outcome), margin = 1), 3)

# =============================================================================
# 7. TIME BETWEEN MILESTONES WITHIN A JOURNEY
# =============================================================================
# First time each milestone is reached in each journey
ms <- ev[!is.na(milestone), .(t = min(event_timestamp)), by = .(jid, milestone)]

# Which event names belong to each milestone number (for labelling)
unique(ev[!is.na(milestone), .(milestone, event_name)])[order(milestone)]

# ---- 7a. Are milestones reached in order? -----------------------------------
setorder(ms, jid, t)                               # order by time
ms[, in_order := milestone >= shift(milestone, fill = -Inf), by = jid]
journey_order <- ms[, .(all_in_order = all(in_order)), by = jid]
mean(journey_order$all_in_order)                   # share of journeys fully in order

# Which milestones are reached "too early" most often?
ms[in_order == FALSE, .N, by = milestone][order(-N)]

# Skipped milestones: reached a later milestone without an earlier one
all_ms  <- sort(unique(ms$milestone))
reached <- ms[, .(n_reached = .N, max_ms = max(milestone)), by = jid]
reached[, n_possible := sapply(max_ms, function(m) sum(all_ms <= m))]
mean(reached$n_reached < reached$n_possible)       # share that skipped at least one

# ---- 7b. Time between consecutive milestones --------------------------------
setorder(ms, jid, milestone)                       # order by milestone number
ms[, prev_milestone := shift(milestone), by = jid]
ms[, days_from_prev := as.numeric(difftime(t, shift(t), units = "days")), by = jid]

transitions <- ms[!is.na(prev_milestone),
                  .(n_journeys     = .N,
                    median_days    = median(days_from_prev),
                    p25            = quantile(days_from_prev, 0.25),
                    p75            = quantile(days_from_prev, 0.75),
                    p90            = quantile(days_from_prev, 0.90),
                    share_same_day = mean(abs(days_from_prev) < 1),
                    share_negative = mean(days_from_prev < 0)),   # out of order
                  by = .(prev_milestone, milestone)]
transitions[order(prev_milestone, milestone)]

ms[, transition := paste(prev_milestone, "->", milestone)]
boxplot(days_from_prev ~ transition, data = ms[!is.na(prev_milestone) & days_from_prev >= 0],
        outline = FALSE, las = 2, ylab = "Days", xlab = "",
        main = "Days between consecutive milestones (outliers hidden)")

# ---- 7c. Time from journey start to each milestone --------------------------
ms <- merge(ms, unique(ev[, .(jid, journey_start)]), by = "jid")
ms[, days_from_start := as.numeric(difftime(t, journey_start, units = "days"))]

ms[, .(n_journeys  = .N,
       median_days = median(days_from_start),
       p25         = quantile(days_from_start, 0.25),
       p75         = quantile(days_from_start, 0.75),
       p90         = quantile(days_from_start, 0.90)),
   by = milestone][order(milestone)]

# =============================================================================
# 8. TIME SPENT IN EACH STAGE BEFORE REACHING THAT STAGE'S MILESTONE
# =============================================================================
# Stage entry     = first event of that stage in the journey
# Stage milestone = first milestone event belonging to that stage
# Time to milestone = milestone time - stage entry

# Which milestone(s) belong to each stage? (expect one per stage)
stage_ms <- unique(ev[!is.na(milestone), .(stage, milestone)])
stage_ms[order(milestone)]
stage_ms[, .N, by = stage][N > 1]                 # stages with >1 milestone: check these

# Entry into each stage (only stages that have a milestone)
stage_times <- ev[stage %in% stage_ms$stage,
                  .(stage_start = min(event_timestamp),
                    stage_last  = max(event_timestamp),
                    n_events    = .N),
                  by = .(jid, stage)]

# When the stage's milestone was first reached
ms_time <- ev[!is.na(milestone), .(ms_time = min(event_timestamp)), by = .(jid, stage)]

stage_times <- merge(stage_times, ms_time, by = c("jid", "stage"), all.x = TRUE)
stage_times[, reached := !is.na(ms_time)]
stage_times[, days_to_ms := as.numeric(difftime(ms_time, stage_start, units = "days"))]

# Journeys that entered the stage but never reached its milestone:
# time from stage entry to the last event in that stage
stage_times[reached == FALSE,
            days_in_stage := as.numeric(difftime(stage_last, stage_start, units = "days"))]

# Events in the stage before the milestone
ev_ms <- merge(ev[, .(jid, stage, event_timestamp)], ms_time, by = c("jid", "stage"))
n_before <- ev_ms[event_timestamp < ms_time, .(n_events_before_ms = .N), by = .(jid, stage)]
stage_times <- merge(stage_times, n_before, by = c("jid", "stage"), all.x = TRUE)
stage_times[reached == TRUE & is.na(n_events_before_ms), n_events_before_ms := 0]
rm(ev_ms)

# Was a promotion issued while the customer was in the stage, before the milestone?
promo_times <- ev[event_name == PROMO, .(jid, promo_time = event_timestamp)]
pm <- merge(stage_times[, .(jid, stage, stage_start, ms_time, stage_last)],
            promo_times, by = "jid", allow.cartesian = TRUE)
# fifelse (not ifelse) so the result stays a date-time
pm[, end_of_window := fifelse(is.na(ms_time), stage_last, ms_time)]
promo_in_stage <- pm[promo_time >= stage_start & promo_time < end_of_window,
                     .(promo_in_stage = TRUE), by = .(jid, stage)]
stage_times <- merge(stage_times, unique(promo_in_stage), by = c("jid", "stage"), all.x = TRUE)
stage_times[is.na(promo_in_stage), promo_in_stage := FALSE]
rm(pm)

# Attach milestone number so stages print in journey order
stage_times <- merge(stage_times, stage_ms[!duplicated(stage)], by = "stage")

# ---- Summary per stage ------------------------------------------------------
stage_summary <- stage_times[, .(
  n_entered          = .N,
  share_reached      = mean(reached),
  median_days        = median(days_to_ms, na.rm = TRUE),   # among those who reached it
  p25                = quantile(days_to_ms, 0.25, na.rm = TRUE),
  p75                = quantile(days_to_ms, 0.75, na.rm = TRUE),
  p90                = quantile(days_to_ms, 0.90, na.rm = TRUE),
  share_same_day     = mean(days_to_ms < 1, na.rm = TRUE),
  median_events      = as.numeric(median(n_events_before_ms, na.rm = TRUE)),
  share_promo_before = mean(promo_in_stage)
), by = .(milestone, stage)]
stage_summary[order(milestone)]

# Distribution per stage (journeys that reached the milestone)
boxplot(days_to_ms ~ stage, data = stage_times[reached == TRUE],
        outline = FALSE, las = 2, ylab = "Days", xlab = "",
        main = "Days from stage entry to stage milestone (outliers hidden)")

# Does time-to-milestone differ for journeys promoted during the stage?
# (descriptive only, NOT causal)
stage_times[reached == TRUE,
            .(n = .N, median_days = median(days_to_ms)),
            by = .(milestone, stage, promo_in_stage)][order(milestone, promo_in_stage)]

# =============================================================================
# 9-12. FROM final_EDA.R (Emily's exploratory analysis), ON THE CLEANED DATA
# =============================================================================
# Sections 4, 5, 7 and 8 of final_EDA.R, which explored the RAW data. Here they
# run on the cleaned data (duplicates removed, first journey per customer,
# approved customers only), so each customer has exactly one journey (jid) and
# customer-level and journey-level counts are the same.
# Comments marked "raw:" give the result on the raw data for comparison; the
# cleaned numbers will differ.
# Elsewhere: the raw-only checks (ID structure, inactivity gaps, declines) are
# in Part A of 20261210DataCleaning FINAL.R; approval-to-order and
# approval-to-promotion timing is in 1209DataExploration(time between milestones).R.

# Event IDs (match on ed_id: names in the data differ from event-definitions.csv)
ED_PROMO     <- 1                            # promotion_created
ED_CLICK     <- 2                            # campaign_click
ED_SHIPPED   <- 28                           # order_shipped
ED_APPROVED  <- c(12, 15)                    # application web / phone approved
ED_APP_STEPS <- c(13, 16, 14, 17, 3, 19)     # declined, pending, web_submit, web_view
ED_SEVEN     <- c(2, 9, 10, 22, 23, 20, 21)  # Discover events + catalog email / mail
ED_CAT_EMAIL <- 20                           # catalog_(email)_(experian)
ED_CAT_MAIL  <- 21                           # catalog_(mail)

setorder(ev, jid, step)                      # journey order (step = 1..N after cleaning)
N_JOUR <- uniqueN(ev$jid)                    # journeys = customers after cleaning

# One row per journey with the flags used in sections 9, 10 and 12
J <- ev[, .(seven        = any(ed_id %in% ED_SEVEN),
            promo        = any(ed_id == ED_PROMO),
            email        = any(ed_id == ED_CAT_EMAIL),
            mail         = any(ed_id == ED_CAT_MAIL),
            click        = any(ed_id == ED_CLICK),
            appr         = any(ed_id %in% ED_APPROVED),
            shipped      = any(ed_id == ED_SHIPPED),
            last_shipped = ed_id[.N] == ED_SHIPPED,
            n_promo      = sum(ed_id == ED_PROMO)), by = jid]

# =============================================================================
# 9. CONTACT EVENTS: catalogs, Discover events, promotions
# =============================================================================
# ---- 9a. Catalog email (Experian) / catalog mail ----------------------------
J[, .(group = c("email", "mail", "both", "email only", "mail only", "either"),
      n     = c(sum(email), sum(mail), sum(email & mail),
                sum(email & !mail), sum(mail & !email), sum(email | mail)))][
  , pct := round(100 * n / N_JOUR, 2)][]
# raw: either = 42.5% of journeys (44.1% of customers); email only is rare (580)

# ---- 9b. The 7 Discover + catalog events ------------------------------------
J[, .(journeys_with_any = sum(seven), pct = round(100 * mean(seven), 2))]
ev[ed_id %in% ED_SEVEN, .(journeys = uniqueN(jid), rows = .N), by = event_name][
  , pct_journeys := round(100 * journeys / N_JOUR, 2)][order(-journeys)]
# raw: 1,319,313 journeys (76%) had at least one

# ---- 9c. promotion_created reach --------------------------------------------
J[, .(journeys_promoted = sum(promo), pct = round(100 * mean(promo), 2))]
summary(J[promo == TRUE, n_promo])           # promotions per promoted journey
# raw: 1,307,962 journeys promoted, median 5 promotions each

# ---- 9d. Overlap: the 7 events x promotion_created --------------------------
J[, table(seven, promo)]
J[seven == TRUE, mean(promo)]                # share of journeys with any of the 7 that were promoted
# raw: ~81%

# Journeys with any of the 7 but no promotion: which events did they have?
no_promo <- J[seven & !promo, jid]
np <- ev[jid %in% no_promo & ed_id %in% ED_SEVEN]
np[, .(journeys = uniqueN(jid)), by = event_name][
  , pct := round(100 * journeys / length(no_promo), 2)][order(-journeys)]
np[, .(combo = paste(sort(unique(event_name)), collapse = " + ")), by = jid][
  , .N, by = combo][, pct := round(100 * N / length(no_promo), 2)][order(-N)]
# raw: 79% campaign_click only; catalog mail only 7% (vs 57% overall)
rm(no_promo, np)

# =============================================================================
# 10. PROMOTIONS VS THE FIRST APPROVAL
# =============================================================================
# Step of the first approval and the first promotion in each journey
J[ev[, .(first_appr_step  = { s <- step[ed_id %in% ED_APPROVED]; if (length(s)) min(s) else NA_integer_ },
         first_promo_step = { s <- step[ed_id == ED_PROMO];      if (length(s)) min(s) else NA_integer_ }),
     by = jid],
  on = "jid", `:=`(first_appr_step = i.first_appr_step, first_promo_step = i.first_promo_step)]
# Number of promotions before the first approval
J[merge(ev[ed_id == ED_PROMO, .(jid, step)], J[, .(jid, first_appr_step)], by = "jid")[
    step < first_appr_step, .N, by = jid], on = "jid", n_promo_before := i.N]
J[is.na(n_promo_before), n_promo_before := 0L]
J[, promo_before_appr := !is.na(first_promo_step) & !is.na(first_appr_step) &
    first_promo_step < first_appr_step]

J[, .(journeys = .N, with_approval = sum(appr), approval_and_promo = sum(appr & promo),
      promo_before_approval = sum(promo_before_appr), promo_no_approval = sum(promo & !appr))]
# raw: 94,351 journeys promoted before the first approval. After cleaning every
#      journey is approved, so promo_no_approval should be 0.
summary(J[n_promo_before > 0, n_promo_before])   # promotions before approval, among those with any

# Application declined / pending / submit / view events in a group of journeys
# (before_approval = TRUE: only those before the journey's first approval)
app_breakdown <- function(jids, before_approval = FALSE) {
  d <- merge(ev[jid %in% jids & ed_id %in% ED_APP_STEPS, .(jid, step, event_name)],
             J[, .(jid, first_appr_step)], by = "jid")
  if (before_approval) d <- d[step < first_appr_step]
  out <- d[, .(journeys = uniqueN(jid)), by = event_name][order(-journeys)]
  rbind(out, data.table(event_name = c("ANY of these", "NONE of these"),
                        journeys   = c(uniqueN(d$jid), length(jids) - uniqueN(d$jid))))[
    , pct := round(100 * journeys / length(jids), 2)][]
}
app_breakdown(J[promo_before_appr == TRUE, jid])                          # raw: 73.7% have any
app_breakdown(J[promo_before_appr == TRUE, jid], before_approval = TRUE)  # raw: 66.9% before approval

# Were those pre-approval application events before or after the first promotion?
pre_appr <- merge(ev[jid %in% J[promo_before_appr == TRUE, jid] & ed_id %in% ED_APP_STEPS,
                     .(jid, step, event_name)],
                  J[, .(jid, first_appr_step, first_promo_step)], by = "jid")[step < first_appr_step]
pre_appr[, before_promo := step < first_promo_step]
pre_appr[, .(n_before = sum(before_promo), n_after = sum(!before_promo)), by = jid][
  , timing := fifelse(n_after == 0, "all before promo",
                      fifelse(n_before == 0, "all after promo", "mixed"))][
  , .N, by = timing][, pct := round(100 * N / sum(N), 2)][]
pre_appr[, .(journeys = uniqueN(jid), any_before_promo = uniqueN(jid[before_promo]),
             any_after_promo = uniqueN(jid[!before_promo])), by = event_name][order(-journeys)]
# raw: 69% all after the promotion -> typical order is promotion -> application -> approval
rm(pre_appr)

# =============================================================================
# 11. THE TYPICAL JOURNEY
# =============================================================================
# Journey duration (days)
summary(ev[, as.numeric(difftime(max(event_timestamp), min(event_timestamp), units = "days")),
           by = jid]$V1)

# First and last events
ev[step == 1, .N, by = event_name][, pct := round(100 * N / N_JOUR, 1)][order(-N)]
ev[ev[, .I[.N], by = jid]$V1, .N, by = event_name][, pct := round(100 * N / N_JOUR, 1)][order(-N)]

# Share of journeys with each event, and its median relative position
# (0 = journey start, 1 = journey end); events in at least 1% of journeys
ev[, .(event_name, stage, rel_pos = if (.N > 1) (step - 1) / (.N - 1) else 0), by = jid][
  , .(journeys = uniqueN(jid), med_rel_pos = round(median(rel_pos), 2)), by = .(stage, event_name)][
  , pct_journeys := round(100 * journeys / N_JOUR, 1)][pct_journeys >= 1][order(med_rel_pos)]

# Milestones: share reaching each, highest reached, most common orders
# (section 7 above looks at order and timing in more detail)
ms_first <- ev[!is.na(milestone), .(step = min(step)), by = .(jid, milestone)]
ms_first[, .(journeys = .N, pct = round(100 * .N / N_JOUR, 1)), by = milestone][order(milestone)]
ms_first[, .(max_milestone = max(milestone)), by = jid][
  , .N, by = max_milestone][, pct := round(100 * N / N_JOUR, 1)][order(max_milestone)]
ms_first[order(jid, step), .(seq = paste(milestone, collapse = ">")), by = jid][
  , .N, by = seq][order(-N)][1:10]
# raw: 74.5% stop at milestone 1 (approval); 18.6% reach 6 (shipped); 2-4 in any order
rm(ms_first)

# Order in which stages first appear (ignoring promotions and Prospecting).
# As in final_EDA.R, campaignemail_clicked counts as Discover here.
ev[, .(jid, step, stage2 = fifelse(event_name == "campaignemail_clicked", "Discover", stage))][
  !stage2 %in% c("promotion", "Prospecting"), .(step = min(step)), by = .(jid, stage2)][
  order(jid, step), .(seq = paste(stage2, collapse = " > ")), by = jid][
  , .N, by = seq][, pct := round(100 * N / N_JOUR, 2)][order(-N)][1:12]
# raw: top path Discover > Apply for Credit > First Purchase (19.4%)

# =============================================================================
# 12. campaign_click VS promotion_created VS order_shipped
# =============================================================================
J[click == TRUE, .(journeys = .N, with_promo = sum(promo), without_promo = sum(!promo),
                   shipped_anywhere = sum(shipped), ends_in_shipped = sum(last_shipped))]
J[, .(journeys = .N, pct_shipped = round(100 * mean(shipped), 2)), by = .(click, promo)][
  order(-click, -promo)]
# raw: 238,186 click journeys had no promotion; 17.9% of click journeys shipped
#      (vs 19.5% without). Promoted journeys ship less, likely because promotions
#      pile up in journeys that stall after approval (reverse causation), which is
#      why the analysis counts promotions only in a fixed window after approval.
