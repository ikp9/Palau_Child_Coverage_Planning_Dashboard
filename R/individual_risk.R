# FSM/RMI definition: overdue non-MMR = 20, overdue MMR = 55, recency = 0-25.
palau_individual_risk <- function(utd_no_mmr, mmr_utd, days_since_last_vax) {
  months <- pmin(pmax(days_since_last_vax / 30.4375, 0), 36)
  months[is.na(months)] <- 36
  20 * as.integer(!is.na(utd_no_mmr) & utd_no_mmr == 0) +
    55 * as.integer(!is.na(mmr_utd) & mmr_utd == 0) + 25 * months / 36
}
