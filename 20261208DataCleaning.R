library(data.table)
library(dplyr)

setwd("/Users/angeliquerubio/Desktop/STATS 420")

raw <- fread("/Users/angeliquerubio/Desktop/STATS 420/export.csv")

head(raw)

subset <- raw[1:100000, ]

###
subset %>%
  sapply(class)

clean_sub <- subset %>% 
  select(-journey_steps_until_end) %>%
  group_by(customer_id, account_id) %>%
  distinct(event_name, ed_id, event_timestamp, .keep_all = TRUE)
  
##
summary1 <- subset %>%
  group_by(customer_id, account_id) %>%
  mutate(thing = paste0(event_name,ed_id,  event_timestamp)) %>%
  summarise(unique = n_distinct(thing))
##
summary2 <- subset %>%
  group_by(customer_id, account_id) %>%
  summarise(records = n())

##
summary <- full_join(summary1, summary2)

## look at one person
person <- subset %>% 
  filter(customer_id == -713843670) %>%
  filter(account_id == 1591935981)
  

### reduce data to avoid duplicate events with exactly the same timestamp
subset_clean <- subset %>%
  select(-journey_steps_until_end) %>%
  distinct()

##
person_accounts <- subset_clean %>%
  group_by(customer_id) %>%
  summarise(unique_accounts = n_distinct(account_id))
## verify that each patient started a new journey after 60 days of inactivity
subset_mod <- subset_clean %>%
  arrange(account_id, event_timestamp) %>%
  group_by(account_id) %>%
  mutate(gap_days = as.numeric(difftime(event_timestamp, lag(event_timestamp), units = "days"))) %>%
  ungroup()

max_gap <- subset_mod %>%
  group_by(account_id) %>%
  summarise(max_gap = max(gap_days, na.rm = TRUE), .groups = "drop") %>%
  filter(is.finite(max_gap))

summary(max_gap$max_gap)
sum(max_gap$max_gap > 60)

subset_mod %>% filter(gap_days > 60)

hist(subset_mod$gap_days)

## look at one patient example
person_example <- subset_mod %>%
  filter(customer_id == 868699048) %>%
  filter(account_id == 548463303)
#
event_definitions <- fread("/Users/angeliquerubio/Desktop/STATS 420/export.csv")