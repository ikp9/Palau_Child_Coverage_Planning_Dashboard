# Reconcile the current outputs with their source reports, without printing patient records.
suppressPackageStartupMessages({library(dplyr); library(readr); library(lubridate)})
source("R/report_inputs.R")
source("R/individual_risk.R")
source("R/community_priority.R")
source("R/palau_geography.R")
reports <- resolve_palau_reports("data/Raw Patient Data")
routine <- janitor::clean_names(readxl::read_excel(reports[["routine"]], guess_max = 100000))
allvax <- janitor::clean_names(readxl::read_excel(reports[["allvax"]], guess_max = 100000))
roster <- janitor::clean_names(readxl::read_excel(reports[["roster"]], guess_max = 100000))
patient <- read_csv("data/patient_dashboard.csv", show_col_types = FALSE)
community <- read_csv("data/community_summary.csv", show_col_types = FALSE)
as_of <- dashboard_analysis_date(patient)
roster <- roster %>% mutate(age_months = floor(time_length(interval(dob, as_of), "months"))) %>%
  filter(between(age_months, 2, 83), toupper(trimws(clinic_status)) == "ACTIVE")
stopifnot(!anyDuplicated(patient$patient_id), setequal(patient$patient_id, roster$patient_id),
          all(patient$age_months == roster$age_months[match(patient$patient_id, roster$patient_id)]),
          all(patient$onreminder == as.integer(patient$patient_id %in% routine$patient_id)))
only_allvax <- patient$patient_id %in% setdiff(allvax$patient_id, routine$patient_id)
roster_county <- standardize_palau_county(roster$county[match(patient$patient_id, roster$patient_id)])
valid_roster <- roster_county %in% community$county
allvax_county <- standardize_palau_county(allvax$county[match(patient$patient_id, allvax$patient_id)])
fill_from_allvax <- !valid_roster & allvax_county %in% community$county
stopifnot(all(patient$county[valid_roster] == roster_county[valid_roster]),
          all(patient$geography_assignment_source[valid_roster] == "Roster county"),
          all(patient$county[fill_from_allvax] == allvax_county[fill_from_allvax]),
          all(patient$geography_assignment_source[fill_from_allvax] == "ALLVAX county"))
stopifnot(any(only_allvax), all(patient$onreminder[only_allvax] == 0),
          all(is.na(patient$immunization_recommendations[patient$onreminder == 0])))
for (variable in c("need_dtap", "need_ipv", "need_hib", "need_hepb", "need_pcv", "need_rota")) {
  stopifnot(!any(patient[[variable]][only_allvax] == 1, na.rm = TRUE))
}
stopifnot(nrow(community) == 16, sum(community$child_population) == nrow(patient),
          all(!is.na(patient$latitude)), all(!is.na(patient$longitude)),
          isTRUE(all.equal(patient$individual_risk_score,
                           palau_individual_risk(patient$utd_no_mmr, patient$mmr_utd, patient$days_since_last_vax))))
expected_score <- round(.9 * community$community_patient_risk_component +
                        .05 * community$transmission_component + .05 * community$burden_component, 1)
stopifnot(isTRUE(all.equal(community$priority_score, expected_score)),
          all(is.na(community$priority_score[community$child_population == 0])),
          !any(community$priority_group[community$child_population <= 10] == "High", na.rm = TRUE))
vaccine_map <- c(DTaP = "need_dtap", IPV = "need_ipv", MMR = "need_mmr", Hib = "need_hib", HepB = "need_hepb", PCV = "need_pcv")
needs <- read_csv("data/community_vaccine_needs.csv", show_col_types = FALSE)
for (vaccine in names(vaccine_map)) {
  stopifnot(sum(needs$children_due[needs$vaccine == vaccine]) == sum(patient[[vaccine_map[[vaccine]]]] == 1, na.rm = TRUE))
}

workbook <- latest_dated_file("data/Analytic Code Output", "^Community Priority Score_.*\\.xlsx$", "priority workbook")
stopifnot(identical(readxl::excel_sheets(workbook), c("Community Priorities", "Definitions")))
scores <- readxl::read_excel(workbook, sheet = "Community Priorities", skip = 5)
stopifnot(identical(names(scores), c("State", "County", "UTD (%)", "MMR UTD (%)", "UTD excluding MMR (%)",
  "Median time since vaccination (months)", "Population Density", "Priority Score", "Priority Level",
  "Priority Rank", "Number of Children", "Children Not UTD", "Data Quality Flag")))
expected <- community[order(community$priority_rank, community$state, community$county, na.last = TRUE), ]
stopifnot(identical(scores$County, expected$county),
          isTRUE(all.equal(scores$`Priority Score`, expected$priority_score)),
          isTRUE(all.equal(scores$`UTD (%)`, expected$utd_coverage / 100)),
          isTRUE(all.equal(scores$`MMR UTD (%)`, expected$mmr_coverage / 100)),
          isTRUE(all.equal(scores$`Number of Children`, expected$child_population)),
          identical(scores$`Data Quality Flag`, expected$data_quality_flag))
cat("Pipeline reconciliation and Excel export checks passed.\n")
cat("Active children:", nrow(patient), "; routine reminder:", sum(patient$onreminder),
    "; ALLVAX-only cohort children:", sum(only_allvax),
    "; ALLVAX county assignments:", sum(patient$geography_assignment_source == "ALLVAX county"), "\n")
