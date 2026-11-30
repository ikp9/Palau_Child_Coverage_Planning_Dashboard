source("R/individual_risk.R")
source("R/community_priority.R")

stopifnot(identical(palau_individual_risk(c(1, 0, 1, 0), c(1, 1, 0, 0), rep(0, 4)),
                    c(0, 20, 55, 75)))
stopifnot(palau_individual_risk(1, NA, NA) == 25,
          palau_individual_risk(0, 0, 36 * 30.4375) == 100,
          palau_individual_risk(0, 0, 10000) == 100,
          palau_individual_risk(1, 1, -30) == 0)

fixture <- data.frame(
  county = c("Large High", "Small High", "Moderate", "Moderate Tie", "Unknown", "Unknown 10", "Unknown 11", "Unknown 30", "Empty"),
  region = "PALAU", child_population = c(50, 10, 50, 50, 31, 10, 11, 30, 0),
  community_patient_risk_component = c(90, 95, 60, 60, 10, 90, 60, 60, NA),
  transmission_component = 0, burden_component = 0,
  utd_coverage = 80, mmr_coverage = 80,
  data_quality_flag = c(rep("Ready", 4), rep("Missing coordinates", 4), "No analytic children")
)
low <- fixture[rep(1, 3), ]
low$county <- c("Low A", "Low B", "Low C")
low$community_patient_risk_component <- c(20, 30, 40)
fixture <- rbind(fixture, low)
result <- apply_community_priority(fixture)
row <- function(name) result[result$county == name, ]
stopifnot(row("Large High")$priority_score == 81,
          row("Small High")$priority_score == 85.5,
          row("Small High")$priority_group == "Moderate",
          row("Unknown")$priority_group == "High",
          row("Unknown 10")$priority_group == "Moderate",
          row("Unknown 11")$priority_group == "Moderate",
          row("Unknown 30")$priority_group == "Moderate",
          row("Small High")$priority_rank > row("Moderate")$priority_rank,
          row("Moderate")$priority_rank == row("Moderate Tie")$priority_rank,
          is.na(row("Empty")$priority_score), is.na(row("Empty")$priority_rank),
          grepl("Missing coordinates; Small denominator", row("Unknown 10")$data_quality_flag),
          grepl("Data quality review required", row("Unknown")$data_quality_flag),
          !grepl("Data quality review required", row("Unknown 30")$data_quality_flag),
          identical(result, apply_community_priority(result)))

# Coverage overrides, missing coverage, ties and empty cohorts.
fixture$child_population <- 20
fixture$community_patient_risk_component <- 40
fixture$utd_coverage <- c(29.9, 30, rep(NA, nrow(fixture) - 2))
fixture$mmr_coverage <- c(80, 49.9, 50, rep(NA, nrow(fixture) - 3))
equal <- apply_community_priority(fixture)
stopifnot(all(as.character(equal$priority_group[match(fixture$county[1:2], equal$county)]) == "High"),
          equal$priority_group[match("Moderate", equal$county)] == "Low")
fixture$child_population <- 0
stopifnot(all(is.na(apply_community_priority(fixture)$priority_score)))
cat("Priority score, review, ranking, and empty-cohort checks passed.\n")
