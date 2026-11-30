# Exercise reactive age/county filters, needs tables and all app outputs.
app_environment <- new.env(parent = globalenv())
invisible(source("app.R", local = app_environment, encoding = "UTF-8"))
with(app_environment, shiny::testServer(server, {
  session$setInputs(planning_jurisdiction = "PALAU", planning_age_group = "2_83",
                   coverage_jurisdiction = "PALAU", coverage_age_group = "2_83",
                   coverage_map_indicator = "coverage_utd", min_priority = 0, ready_only = FALSE,
                   community_id = "PALAU__KOROR")
  stopifnot(nrow(planning_scope()) == nrow(patient),
            sum(reminder_map_data()$active_reminder) == sum(patient$onreminder == 1),
            output$planning_reminder == format(sum(patient$onreminder == 1), big.mark = ","))
  for (age in names(coverage_age_ranges)) {
    session$setInputs(planning_age_group = age, coverage_age_group = age)
    bounds <- coverage_age_ranges[[age]]
    expected <- patient[patient$age_months >= bounds[1] & patient$age_months <= bounds[2], ]
    stopifnot(setequal(planning_scope()$patient_id, expected$patient_id),
              nrow(coverage_age_data()) == nrow(expected))
    vaccine <- summarise_planning_needs(planning_scope(), planning_vaccine_map, "Vaccine", "Due")
    stopifnot(vaccine$Due[vaccine$Vaccine == "MMR"] == sum(expected$need_mmr == 1, na.rm = TRUE))
  }
  session$setInputs(planning_age_group = "2_83", planning_jurisdiction = "AIRAI",
                   coverage_age_group = "2_83", coverage_jurisdiction = "AIRAI")
  stopifnot(all(planning_scope()$county == "AIRAI"), all(coverage_age_data()$county == "AIRAI"))
  session$setInputs(planning_jurisdiction = "PALAU", coverage_jurisdiction = "PALAU")
  for (name in c("n_children", "n_not_utd", "n_high", "n_mmr", "overview_map", "coverage_map",
                 "priority_table", "coverage_children", "coverage_utd_percent", "coverage_bar",
                 "vaccination_coverage_map", "planning_children", "planning_reminder", "planning_counties",
                 "planning_reminder_map", "planning_vaccine_table", "planning_product_table",
                 "community_profile", "components_plot", "vax_table", "product_table", "quality_table")) {
    stopifnot(!is.null(output[[name]]))
  }
  empty_county <- community$county[community$child_population == 0][1]
  session$setInputs(planning_jurisdiction = empty_county)
  stopifnot(nrow(planning_scope()) == 0, output$planning_children == "0", output$planning_reminder == "0", output$planning_counties == "0")
  stopifnot(all(summarise_planning_needs(planning_scope(), planning_vaccine_map, "Vaccine", "Due")$Due == 0))
}))
cat("App outputs, all age filters, county filters and empty selection checks passed.\n")
