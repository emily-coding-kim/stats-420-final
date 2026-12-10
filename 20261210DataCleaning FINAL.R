
library(data.table)

SHIPPED <- "order_shipped"       # check exact spelling in the event table (step 1)
PROMO   <- "promotion_created"

# Event(s) that mean the customer was APPROVED for credit.
APPROVED_EVENTS <- c("application_phone_approved", "application_web_approved")

setwd("/Users/angeliquerubio/Desktop/STATS 420") # read in data
#Read in data
ev <- fread("/Users/angeliquerubio/Desktop/STATS 420/export.csv")

ev[, event_timestamp := as.POSIXct(event_timestamp, tz = "UTC")]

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
ev_clean <- ev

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

draw_flowchart(flow, "Clean Fingerhut Data 20261210/flowchart.png")
fwrite(flow, "Clean Fingerhut Data 20261210/flowchart_counts.csv")

# =============================================================================
# PART D: JOURNEY-LEVEL OUTCOME TABLE
# =============================================================================
data_end <- max(ev_clean$event_timestamp) 
journeys <- ev_clean[, .(customer_id  = customer_id[1],
                         start        = min(event_timestamp),
                         end          = max(event_timestamp),
                         n_events     = .N,
                         shipped      = any(event_name == SHIPPED),
                         n_promotions = sum(event_name == PROMO)),
                     by = account_id]

journeys[, days_inactive := as.numeric(difftime(data_end, end, units = "days"))]

journeys[, outcome := "ongoing"]
journeys[shipped == FALSE & days_inactive > 60, outcome := "unsuccessful"]
journeys[shipped == TRUE, outcome := "successful"]

table(journeys$outcome)

# ---- Save -------------------------------------------------------------------
saveRDS(ev_clean, "Clean Fingerhut Data 20261210/events_clean.rds")
saveRDS(journeys, "Clean Fingerhut Data 20261210/journeys.rds")
