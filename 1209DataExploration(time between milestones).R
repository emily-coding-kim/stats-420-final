APPROVED_EVENTS <- c("application_phone_approved", "application_web_approved")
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