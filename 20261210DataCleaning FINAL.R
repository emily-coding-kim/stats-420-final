
library(data.table)

SHIPPED <- "order_shipped"       # check exact spelling in the event table (step 1)
PROMO   <- "promotion_created"

# Event(s) that mean the customer was APPROVED for credit.
APPROVED_EVENTS <- c("application_phone_approved", "application_web_approved")

# Read in data (raw_data is read once per session by "00 Load Data.R")
source("00 Load Data.R")   # paths and data loaders

# Work on a copy: data.table edits by reference, so this keeps raw_data
# untouched and the cleaning can be rerun without reading the file again.
ev <- copy(load_raw_data())

# Remove stray whitespace in IDs stored as text
if (is.character(ev$customer_id)) ev[, customer_id := trimws(customer_id)]
if (is.character(ev$account_id))  ev[, account_id  := trimws(account_id)]

# ---- Flowchart log ----------------------------------------------------------
# Each call records how many records, customers and journeys remain.
flow <- data.table()
log_step <- function(dt, box_label, reason = NA) {
  flow <<- rbind(flow, data.table(
    box       = box_label,
    reason    = reason,                       # why rows were excluded at this step
    records   = nrow(dt),
    customers = length(unique(dt$customer_id)),
    journeys  = length(unique(dt$account_id))
  ))
}

start_label <-"Full event log"
log_step(ev, start_label)

# =============================================================================
# PART A: PROFILING (nothing is removed here)
# =============================================================================

# ---- A1. Basic profile ------------------------------------------------------
colSums(is.na(ev))                 # missing values per column
length(unique(ev$customer_id))     # number of customers
length(unique(ev$account_id))      # number of accounts
range(ev$event_timestamp, na.rm = TRUE)   # look for impossible dates

# Event frequency table
event_counts <- ev[, .N, by = .(ed_id, event_name)]
event_counts[order(-N)]

# Help find the approval event: names mentioning approval / rejection
event_counts[grepl("application", event_name, ignore.case = TRUE)]

# ed_id and event_name should match one to one
names_per_id <- ev[, .(n_names = length(unique(event_name))), by = ed_id]
table(names_per_id$n_names)        # should all be 1
ids_per_name <- ev[, .(n_ids = length(unique(ed_id))), by = event_name]
table(ids_per_name$n_ids)          # should all be 1

# ---- A2. Customer <-> account relationship ----------------------------------
cust_acc <- unique(ev[!is.na(account_id) & !is.na(customer_id), .(customer_id, account_id)])

acc_per_cust <- cust_acc[, .N, by = customer_id]
table(acc_per_cust$N)              # accounts (journeys) per customer

cust_per_acc <- cust_acc[, .N, by = account_id]
table(cust_per_acc$N)              # customers per account

# ---- A3. Journey counter check ----------------------------------------------
# In the raw data, account_id identifies the journey.
setorder(ev, account_id, event_timestamp, journey_steps_until_end)
check <- ev[, .(min_step = min(journey_steps_until_end),
                max_step = max(journey_steps_until_end),
                n_rows   = .N),
            by = account_id]
check[, ok := min_step == 1 & max_step == n_rows]
mean(check$ok)                     # share of journeys with a clean 1..N counter

# ---- A4. Inspect duplicates -------------------------------------------------
# Duplicates = same journey, same event, same timestamp.
ev[, n_copies := .N, by = .(account_id, ed_id, event_timestamp)]

dups <- ev[n_copies > 1,
           .(n         = .N,
             step_span = max(journey_steps_until_end) - min(journey_steps_until_end)),
           by = .(account_id, ed_id, event_timestamp)]
nrow(dups)                         # number of duplicate groups
table(dups$n)                      # copies per group
dups[, consecutive := step_span == n - 1]
table(dups$consecutive)            # counter values next to each other?
ev[n_copies > 1, .N, by = event_name][order(-N)]   # which events get duplicated
ev[, n_copies := NULL]

# ---- A5. Timestamp granularity ----------------------------------------------
secs <- as.numeric(ev$event_timestamp)
mean(secs %% 1 != 0, na.rm = TRUE)      # share with fractions of a second
mean(secs %% 60 == 0, na.rm = TRUE)     # share falling exactly on a minute
mean(secs %% 86400 == 0, na.rm = TRUE)  # share at exactly midnight (UTC)
rm(secs)

# =============================================================================
# PART A (continued): RAW-DATA EDA FROM final_EDA.R
# =============================================================================
# Moved here from final_EDA.R (Emily's exploratory analysis). These checks are
# about the RAW event log and are the reasons for the exclusions in Part B
# (B3 shared accounts, B4 first journey only, B5 approved customers only). They
# must run before cleaning: in the cleaned data every customer has one account
# and is approved, so there would be nothing left to see.
# Nothing is removed here; the helper columns are dropped at the end (A11).
# Numbers in the comments are from the full raw file (64,911,906 rows).

# Event IDs (match on ed_id: names in the data differ from event-definitions.csv)
ED_APPROVED  <- c(12, 15)                    # application web / phone approved
ED_DECLINED  <- c(13, 16)                    # application web / phone declined
ED_APP_STEPS <- c(13, 16, 14, 17, 3, 19)     # declined, pending, web_submit, web_view
ED_APPLY_ALL <- c(ED_APPROVED, ED_APP_STEPS) # all 8 "Apply for Credit" events

# ---- A6. Event names vs the data dictionary ---------------------------------
defs <- fread(DICT_PATH)
setnames(defs, 1, "def_name")                # first header may carry a BOM
setdiff(unique(ev$event_name), defs$def_name)          # names written differently in the data
setdiff(unique(ev$ed_id), defs$event_definition_id)    # IDs missing from the dictionary
# -> names differ by parentheses / hyphens, and ed_id 1 (promotion_created) and
#    24 (campaignemail_clicked) are not in the dictionary: join on ed_id, not
#    event_name (the analysis-data script adds these two by hand)

# ---- A7. Journey key = (customer_id, account_id) ----------------------------
# account_id alone is not unique (310 accounts are shared by 2 customers; B3
# removes them), so the raw journey key is the pair.
ev[, raw_jid := .GRP, by = .(customer_id, account_id)]
uniqueN(ev$raw_jid)                          # 1,735,767 journeys (vs 1,735,457 account_ids)

# Full rows for the accounts linked to more than one customer (to inspect them)
acct_multi_cust <- ev[account_id %in% ev[, uniqueN(customer_id), by = account_id][V1 > 1, account_id]]
setorder(acct_multi_cust, account_id, customer_id, event_timestamp)
acct_multi_cust

# Validate each journey: steps are exactly 1..N, exactly one step-1 row, and
# step order = time order
setorder(ev, raw_jid, journey_steps_until_end)
ev[, .(ok      = min(journey_steps_until_end) == 1 & max(journey_steps_until_end) == .N &
                 uniqueN(journey_steps_until_end) == .N,
       n_step1 = sum(journey_steps_until_end == 1),
       time_ok = !is.unsorted(event_timestamp)), by = raw_jid][
  , .(steps_1_to_N = sum(ok), one_step1 = sum(n_step1 == 1),
      time_ordered = sum(time_ok), journeys = .N)]
# -> all 1,735,767 journeys pass all three checks

# Journeys per customer, and events per journey
ev[, .(n = uniqueN(raw_jid)), by = customer_id][, .(customers = .N), by = n][order(n)]
summary(ev[, .N, by = raw_jid]$N)            # median 25, mean 37.4, max 3,299
ev[customer_id == 705755561][order(event_timestamp)]   # example: a customer with 3 journeys

# ---- A8. Do 60+ day inactivity gaps start a new account? --------------------
# Gap to the customer's previous event (customer level, time order), and
# whether that event is on a different account than the previous one.
setorder(ev, customer_id, event_timestamp, account_id, journey_steps_until_end)
ev[, `:=`(gap_days    = as.numeric(difftime(event_timestamp, shift(event_timestamp), units = "days")),
          new_account = account_id != shift(account_id)), by = customer_id]

gaps <- ev[!is.na(gap_days), .(gap_days, new_account, event_name)]
gaps[, table(gap_60plus = gap_days >= 60, new_account)]
summary(gaps[new_account == FALSE & gap_days >= 60, gap_days])   # long gaps within an account
uniqueN(ev[new_account == FALSE & gap_days >= 60, raw_jid])       # journeys with such a gap
summary(gaps[new_account == TRUE, gap_days])                     # gap at an account switch
# -> 695,020 within-account 60+ day gaps vs 61,975 at account switches; 8,556
#    switches happen after <60 days (median gap at a switch = 257 days).
#    Inactivity does NOT define a new account; a new credit approval does.

# Event that ends a 60+ day break: new account vs the same account continuing
brk <- function(flag) gaps[gap_days >= 60 & new_account == flag, .N, by = event_name][
  , pct := round(100 * N / sum(N), 2)][order(-N)]
brk(TRUE)    # -> application_web_approved 31.7%, application_web_view 29.5%, campaign_click 16.3%
brk(FALSE)   # -> promotion_created 64.0%, browse_products 16.9%, catalog/email ~10%

# ---- A9. New accounts after a break that open with an approval --------------
# Did these customers apply for credit in an earlier account?
cases <- ev[new_account == TRUE & gap_days >= 60 & ed_id == 12,
            .(customer_id, new_jid = raw_jid, new_start = event_timestamp)]
prev <- unique(ev[cases, on = .(customer_id), allow.cartesian = TRUE, nomatch = 0][
  raw_jid != new_jid & event_timestamp < new_start & ed_id %in% ED_APPLY_ALL,
  .(customer_id, event_name)])
n_cases <- uniqueN(cases$customer_id)
c(customers = n_cases, with_prior_apply_event = uniqueN(prev$customer_id))
prev[, .(customers = uniqueN(customer_id)), by = event_name][
  , pct := round(100 * customers / n_cases, 2)][order(-customers)]
# -> 19,657 of 19,658 had a prior application event, all of them a prior
#    approval: later accounts are repeat journeys, so B4 keeps the first only

# ---- A10. Declined applications ---------------------------------------------
dec <- ev[ed_id %in% ED_DECLINED]
c(customers = uniqueN(dec$customer_id), journeys = uniqueN(dec$raw_jid), rows = nrow(dec))
# -> 39,269 customers (2.36%)
dec[, .N, by = customer_id][, .(customers = .N), by = .(declines = pmin(N, 5))][order(declines)]  # 5 = 5+
mean(unique(dec$customer_id) %in% ev[ed_id %in% ED_APPROVED, customer_id])  # also approved at some point
# -> 99.9% of declined customers are approved at some point (B5 keeps approved customers)

# ---- A10b. Journeys without an approval -------------------------------------
appr_j <- ev[, .(promo = any(ed_id == 1), appr = any(ed_id %in% ED_APPROVED)), by = raw_jid]
appr_j[, .(journeys = .N, pct_with_approval = round(100 * mean(appr), 2),
           promo_no_approval = sum(promo & !appr))]
# -> 99.96% of journeys contain an approval, so approval is not a useful
#    outcome (order shipped is used instead); 100 journeys have promotions but
#    no approval

# Promoted journeys with no approval: which application events do they have?
na_ids <- appr_j[promo & !appr, raw_jid]
na_ev  <- ev[raw_jid %in% na_ids & ed_id %in% ED_APP_STEPS]
rbind(na_ev[, .(journeys = uniqueN(raw_jid)), by = event_name][order(-journeys)],
      data.table(event_name = c("ANY of these", "NONE of these"),
                 journeys   = c(uniqueN(na_ev$raw_jid), length(na_ids) - uniqueN(na_ev$raw_jid))))[
  , pct := round(100 * journeys / length(na_ids), 2)][]
ev[raw_jid %in% na_ids & ed_id %in% c(7, 18, 28), .(journeys = uniqueN(raw_jid)), by = event_name]
# -> 62% have none of these, and many have orders / shipments: the approval is
#    probably missing from the data rather than never given

# ---- A11. Remove the EDA helpers before cleaning ----------------------------
ev[, c("raw_jid", "gap_days", "new_account") := NULL]
rm(defs, acct_multi_cust, gaps, brk, cases, prev, n_cases, dec, appr_j, na_ids, na_ev)

# =============================================================================
# PART B: CLEANING AND EXCLUSIONS (each step is logged)
# =============================================================================

# ---- B1. Missing IDs or timestamps ------------------------------------------
ev <- ev[!is.na(customer_id) & !is.na(account_id) & !is.na(event_timestamp)]
log_step(ev, "Remaining", "Missing customer ID, account ID or timestamp")

# ---- B2. Remove duplicate events --------------------------------------------
# Sorted first, so unique() keeps the copy with the lowest original counter.
setorder(ev, account_id, event_timestamp, journey_steps_until_end)
ev <- unique(ev, by = c("account_id", "ed_id", "event_timestamp"))
log_step(ev, "Remaining", "Duplicate events (same journey, event and timestamp)")

# ---- B3. Exclude accounts linked to more than one customer ------------------
cust_per_acc <- ev[, .(n_cust = length(unique(customer_id))), by = account_id]
shared_acc   <- cust_per_acc[n_cust > 1, account_id]
length(shared_acc)
ev <- ev[!account_id %in% shared_acc]
log_step(ev, "Remaining", "Journey (account) linked to more than one customer")

# ---- B4. Keep only each customer's first account (journey) ------------------
acc_start <- ev[, .(acc_start = min(event_timestamp)), by = .(customer_id, account_id)]
setorder(acc_start, customer_id, acc_start)
first_acc <- acc_start[!duplicated(customer_id)]       # earliest account per customer
ev <- ev[account_id %in% first_acc$account_id]
log_step(ev, "Remaining", "Not the customer's first journey")

# ---- B5. Keep only approved customers ---------------------------------------
if (!any(APPROVED_EVENTS %in% ev$event_name)) {
  stop("None of APPROVED_EVENTS appear in the data. Check the event table (A1) and update the setting.")
}
approved_cust <- unique(ev[event_name %in% APPROVED_EVENTS, customer_id])
ev <- ev[customer_id %in% approved_cust]
log_step(ev, "Remaining", "Not approved for credit")

# ---- B6. Exclude customers promoted after their order shipped ---------------
ship_time  <- ev[event_name == SHIPPED, .(ship_time = min(event_timestamp)), by = customer_id]
promo_ship <- merge(ev[event_name == PROMO, .(customer_id, promo_time = event_timestamp)],
                    ship_time, by = "customer_id")
promo_after_ship_cust <- unique(promo_ship[promo_time > ship_time, customer_id])
length(promo_after_ship_cust)
ev <- ev[!customer_id %in% promo_after_ship_cust]
log_step(ev, "Analytic sample", "Promotion after order shipped")

# ---- Renumber steps within each journey -------------------------------------
setorder(ev, account_id, event_timestamp, journey_steps_until_end)
ev[, step := seq_len(.N), by = account_id]
ev[, journey_steps_until_end := NULL]
df_clean <- ev
rm(ev)

# =============================================================================
# PART C: FLOWCHART
# =============================================================================
flow[, excluded_records   := shift(records)   - records]
flow[, excluded_customers := shift(customers) - customers]
flow[, excluded_journeys  := shift(journeys)  - journeys]
flow

draw_flowchart <- function(flow, file) {
  fmt <- function(x) format(x, big.mark = ",")
  k   <- nrow(flow)
  
  png(file, width = 1600, height = 230 * k, res = 150)
  par(mar = c(0, 0, 0, 0))
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, k))
  
  for (i in 1:k) {
    y <- k - i + 0.5                                  # centre of main box i
    
    # Main box: what remains after this step
    rect(0.03, y - 0.27, 0.50, y + 0.27, col = "grey95")
    text(0.265, y, cex = 0.75,
         paste0(flow$box[i], "\n",
                fmt(flow$records[i]),   " records\n",
                fmt(flow$customers[i]), " customers | ",
                fmt(flow$journeys[i]),  " journeys"))
    
    if (i > 1) {
      # Arrow from the previous box down to this one
      arrows(0.265, y + 0.73, 0.265, y + 0.27, length = 0.08)
      
      # Side box: what was excluded at this step
      y_ex <- y + 0.5
      rect(0.57, y_ex - 0.21, 0.98, y_ex + 0.21)
      text(0.775, y_ex, cex = 0.7,
           paste0("Excluded: ", flow$reason[i], "\n",
                  fmt(flow$excluded_records[i]),   " records | ",
                  fmt(flow$excluded_customers[i]), " customers | ",
                  fmt(flow$excluded_journeys[i]),  " journeys"))
      arrows(0.265, y_ex, 0.57, y_ex, length = 0.08)
    }
  }
  dev.off()
}

draw_flowchart(flow, file.path(OUT_DIR, "flowchart.png"))
fwrite(flow, file.path(OUT_DIR, "flowchart_counts.csv"))

# =============================================================================
# PART D: JOURNEY-LEVEL OUTCOME TABLE
# =============================================================================
data_end <- max(df_clean$event_timestamp) 
journeys_clean <- df_clean[, .(customer_id  = customer_id[1],
                         start        = min(event_timestamp),
                         end          = max(event_timestamp),
                         n_events     = .N,
                         shipped      = any(event_name == SHIPPED),
                         n_promotions = sum(event_name == PROMO)),
                     by = account_id]

journeys_clean[, days_inactive := as.numeric(difftime(data_end, end, units = "days"))]

journeys_clean[, outcome := "ongoing"]
journeys_clean[shipped == FALSE & days_inactive > 60, outcome := "unsuccessful"]
journeys_clean[shipped == TRUE, outcome := "successful"]

table(journeys_clean$outcome)

# ---- Save -------------------------------------------------------------------
saveRDS(df_clean, file.path(OUT_DIR, "events_clean.rds"))
saveRDS(journeys_clean, file.path(OUT_DIR, "journeys.rds"))
