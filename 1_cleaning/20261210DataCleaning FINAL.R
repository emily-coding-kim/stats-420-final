# Cleans the raw event log and builds the journey-level outcome table.
library(data.table)

SHIPPED <- "order_shipped"
PROMO   <- "promotion_created"

# Events that mean the customer was approved for credit
APPROVED_EVENTS <- c("application_phone_approved", "application_web_approved")

source("00 Load Data.R")

# Work on a copy so raw_data stays untouched (data.table edits by reference)
ev <- copy(load_raw_data())

# Remove stray whitespace in IDs stored as text
if (is.character(ev$customer_id)) ev[, customer_id := trimws(customer_id)]
if (is.character(ev$account_id))  ev[, account_id  := trimws(account_id)]

# Flowchart log: records, customers and journeys left after each step
flow <- data.table()
log_step <- function(dt, box_label, reason = NA) {
  flow <<- rbind(flow, data.table(
    box       = box_label,
    reason    = reason,
    records   = nrow(dt),
    customers = length(unique(dt$customer_id)),
    journeys  = length(unique(dt$account_id))
  ))
}

start_label <-"Full event log"
log_step(ev, start_label)

# Part A: profiling (nothing is removed here)

# A1. Basic profile
colSums(is.na(ev))
length(unique(ev$customer_id))
length(unique(ev$account_id))
range(ev$event_timestamp, na.rm = TRUE)

event_counts <- ev[, .N, by = .(ed_id, event_name)]
event_counts[order(-N)]

event_counts[grepl("application", event_name, ignore.case = TRUE)]

# ed_id and event_name should match one to one
names_per_id <- ev[, .(n_names = length(unique(event_name))), by = ed_id]
table(names_per_id$n_names)
ids_per_name <- ev[, .(n_ids = length(unique(ed_id))), by = event_name]
table(ids_per_name$n_ids)

# A2. Customer and account relationship
cust_acc <- unique(ev[!is.na(account_id) & !is.na(customer_id), .(customer_id, account_id)])

acc_per_cust <- cust_acc[, .N, by = customer_id]
table(acc_per_cust$N)

cust_per_acc <- cust_acc[, .N, by = account_id]
table(cust_per_acc$N)

# A3. Journey counter check (account_id identifies the journey)
setorder(ev, account_id, event_timestamp, journey_steps_until_end)
check <- ev[, .(min_step = min(journey_steps_until_end),
                max_step = max(journey_steps_until_end),
                n_rows   = .N),
            by = account_id]
check[, ok := min_step == 1 & max_step == n_rows]
mean(check$ok)

# A4. Duplicates: same journey, same event, same timestamp
ev[, n_copies := .N, by = .(account_id, ed_id, event_timestamp)]

dups <- ev[n_copies > 1,
           .(n         = .N,
             step_span = max(journey_steps_until_end) - min(journey_steps_until_end)),
           by = .(account_id, ed_id, event_timestamp)]
nrow(dups)
table(dups$n)
dups[, consecutive := step_span == n - 1]
table(dups$consecutive)
ev[n_copies > 1, .N, by = event_name][order(-N)]
ev[, n_copies := NULL]

# A5. Timestamp granularity
secs <- as.numeric(ev$event_timestamp)
mean(secs %% 1 != 0, na.rm = TRUE)
mean(secs %% 60 == 0, na.rm = TRUE)
mean(secs %% 86400 == 0, na.rm = TRUE)
rm(secs)

# Raw-data EDA behind the exclusions in Part B (counts are from the full raw file)
ED_APPROVED  <- c(12, 15)                    # application web / phone approved
ED_DECLINED  <- c(13, 16)                    # application web / phone declined
ED_APP_STEPS <- c(13, 16, 14, 17, 3, 19)     # declined, pending, web_submit, web_view
ED_APPLY_ALL <- c(ED_APPROVED, ED_APP_STEPS)

# A6. Event names vs the data dictionary
defs <- fread(DICT_PATH)
setnames(defs, 1, "def_name")                # first header may carry a BOM
setdiff(unique(ev$event_name), defs$def_name)
setdiff(unique(ev$ed_id), defs$event_definition_id)
# Names differ in punctuation and ed_id 1 and 24 are missing, so join on ed_id

# A7. Journey key = (customer_id, account_id), since 310 accounts are shared by 2 customers
ev[, raw_jid := .GRP, by = .(customer_id, account_id)]
uniqueN(ev$raw_jid)                          # 1,735,767 journeys

acct_multi_cust <- ev[account_id %in% ev[, uniqueN(customer_id), by = account_id][V1 > 1, account_id]]
setorder(acct_multi_cust, account_id, customer_id, event_timestamp)
acct_multi_cust

# Check steps are 1..N, one step-1 row, and step order = time order (all journeys pass)
setorder(ev, raw_jid, journey_steps_until_end)
ev[, .(ok      = min(journey_steps_until_end) == 1 & max(journey_steps_until_end) == .N &
                 uniqueN(journey_steps_until_end) == .N,
       n_step1 = sum(journey_steps_until_end == 1),
       time_ok = !is.unsorted(event_timestamp)), by = raw_jid][
  , .(steps_1_to_N = sum(ok), one_step1 = sum(n_step1 == 1),
      time_ordered = sum(time_ok), journeys = .N)]

ev[, .(n = uniqueN(raw_jid)), by = customer_id][, .(customers = .N), by = n][order(n)]
summary(ev[, .N, by = raw_jid]$N)
ev[customer_id == 705755561][order(event_timestamp)]   # example customer with 3 journeys

# A8. Do 60+ day inactivity gaps start a new account?
setorder(ev, customer_id, event_timestamp, account_id, journey_steps_until_end)
ev[, `:=`(gap_days    = as.numeric(difftime(event_timestamp, shift(event_timestamp), units = "days")),
          new_account = account_id != shift(account_id)), by = customer_id]

gaps <- ev[!is.na(gap_days), .(gap_days, new_account, event_name)]
gaps[, table(gap_60plus = gap_days >= 60, new_account)]
summary(gaps[new_account == FALSE & gap_days >= 60, gap_days])
uniqueN(ev[new_account == FALSE & gap_days >= 60, raw_jid])
summary(gaps[new_account == TRUE, gap_days])
# Most 60+ day gaps are within an account, so a new approval (not inactivity) starts a new account

# Event that ends a 60+ day break
brk <- function(flag) gaps[gap_days >= 60 & new_account == flag, .N, by = event_name][
  , pct := round(100 * N / sum(N), 2)][order(-N)]
brk(TRUE)
brk(FALSE)

# A9. Did customers whose new account opens with an approval apply before?
cases <- ev[new_account == TRUE & gap_days >= 60 & ed_id == 12,
            .(customer_id, new_jid = raw_jid, new_start = event_timestamp)]
prev <- unique(ev[cases, on = .(customer_id), allow.cartesian = TRUE, nomatch = 0][
  raw_jid != new_jid & event_timestamp < new_start & ed_id %in% ED_APPLY_ALL,
  .(customer_id, event_name)])
n_cases <- uniqueN(cases$customer_id)
c(customers = n_cases, with_prior_apply_event = uniqueN(prev$customer_id))
prev[, .(customers = uniqueN(customer_id)), by = event_name][
  , pct := round(100 * customers / n_cases, 2)][order(-customers)]
# Nearly all had a prior approval, so later accounts are repeat journeys (B4 keeps the first)

# A10. Declined applications
dec <- ev[ed_id %in% ED_DECLINED]
c(customers = uniqueN(dec$customer_id), journeys = uniqueN(dec$raw_jid), rows = nrow(dec))
dec[, .N, by = customer_id][, .(customers = .N), by = .(declines = pmin(N, 5))][order(declines)]  # 5 = 5+
mean(unique(dec$customer_id) %in% ev[ed_id %in% ED_APPROVED, customer_id])

# A10b. Journeys without an approval (99.96% have one, so order shipped is the outcome)
appr_j <- ev[, .(promo = any(ed_id == 1), appr = any(ed_id %in% ED_APPROVED)), by = raw_jid]
appr_j[, .(journeys = .N, pct_with_approval = round(100 * mean(appr), 2),
           promo_no_approval = sum(promo & !appr))]

# Promoted journeys with no approval: which application events do they have?
na_ids <- appr_j[promo & !appr, raw_jid]
na_ev  <- ev[raw_jid %in% na_ids & ed_id %in% ED_APP_STEPS]
rbind(na_ev[, .(journeys = uniqueN(raw_jid)), by = event_name][order(-journeys)],
      data.table(event_name = c("ANY of these", "NONE of these"),
                 journeys   = c(uniqueN(na_ev$raw_jid), length(na_ids) - uniqueN(na_ev$raw_jid))))[
  , pct := round(100 * journeys / length(na_ids), 2)][]
ev[raw_jid %in% na_ids & ed_id %in% c(7, 18, 28), .(journeys = uniqueN(raw_jid)), by = event_name]
# Many have orders or shipments, so the approval is probably missing from the data

# A11. Remove the EDA helpers before cleaning
ev[, c("raw_jid", "gap_days", "new_account") := NULL]
rm(defs, acct_multi_cust, gaps, brk, cases, prev, n_cases, dec, appr_j, na_ids, na_ev)

# Part B: cleaning and exclusions

# B1. Missing IDs or timestamps
ev <- ev[!is.na(customer_id) & !is.na(account_id) & !is.na(event_timestamp)]
log_step(ev, "Remaining", "Missing customer ID, account ID or timestamp")

# B2. Remove duplicate events (sorted so unique() keeps the lowest original counter)
setorder(ev, account_id, event_timestamp, journey_steps_until_end)
ev <- unique(ev, by = c("account_id", "ed_id", "event_timestamp"))
log_step(ev, "Remaining", "Duplicate events (same journey, event and timestamp)")

# B3. Exclude accounts linked to more than one customer
cust_per_acc <- ev[, .(n_cust = length(unique(customer_id))), by = account_id]
shared_acc   <- cust_per_acc[n_cust > 1, account_id]
length(shared_acc)
ev <- ev[!account_id %in% shared_acc]
log_step(ev, "Remaining", "Journey (account) linked to more than one customer")

# B4. Keep only each customer's first account
acc_start <- ev[, .(acc_start = min(event_timestamp)), by = .(customer_id, account_id)]
setorder(acc_start, customer_id, acc_start)
first_acc <- acc_start[!duplicated(customer_id)]
ev <- ev[account_id %in% first_acc$account_id]
log_step(ev, "Remaining", "Not the customer's first journey")

# B5. Keep only approved customers
if (!any(APPROVED_EVENTS %in% ev$event_name)) {
  stop("None of APPROVED_EVENTS appear in the data. Check the event table (A1) and update the setting.")
}
approved_cust <- unique(ev[event_name %in% APPROVED_EVENTS, customer_id])
ev <- ev[customer_id %in% approved_cust]
log_step(ev, "Remaining", "Not approved for credit")

# B6. Exclude customers promoted after their order shipped
ship_time  <- ev[event_name == SHIPPED, .(ship_time = min(event_timestamp)), by = customer_id]
promo_ship <- merge(ev[event_name == PROMO, .(customer_id, promo_time = event_timestamp)],
                    ship_time, by = "customer_id")
promo_after_ship_cust <- unique(promo_ship[promo_time > ship_time, customer_id])
length(promo_after_ship_cust)
ev <- ev[!customer_id %in% promo_after_ship_cust]
log_step(ev, "Analytic sample", "Promotion after order shipped")

# Renumber steps within each journey
setorder(ev, account_id, event_timestamp, journey_steps_until_end)
ev[, step := seq_len(.N), by = account_id]
ev[, journey_steps_until_end := NULL]
df_clean <- ev
rm(ev)

# Part C: flowchart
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
    y <- k - i + 0.5

    # Main box: what remains after this step
    rect(0.03, y - 0.27, 0.50, y + 0.27, col = "grey95")
    text(0.265, y, cex = 0.75,
         paste0(flow$box[i], "\n",
                fmt(flow$records[i]),   " records\n",
                fmt(flow$customers[i]), " customers | ",
                fmt(flow$journeys[i]),  " journeys"))

    if (i > 1) {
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

# Part D: journey-level outcome table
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

saveRDS(df_clean, file.path(OUT_DIR, "events_clean.rds"))
saveRDS(journeys_clean, file.path(OUT_DIR, "journeys.rds"))
