# Shared between the analysis and dashboard preparation. Palau maps counties.
standardize_palau_county <- function(x) {
  value <- toupper(trimws(gsub("[[:space:]]+", " ", gsub("\u00a0", " ", as.character(x), fixed = TRUE))))
  value[value %in% c("", "NA", "N/A", "UNKNOWN", "UNK", "ZZ-UNKNOWN-PALAU")] <- NA_character_
  value[value %in% c("NGERCHELONG", "NGARACHELONG")] <- "NGARCHELONG"
  value[value %in% "NGEREMLENGUI"] <- "NGAREMLENGUI"
  value
}

palau_geography_lookup <- function(allvax, valid_counties) {
  if (!all(c("patient_id", "county") %in% names(allvax))) {
    stop("ALLVAX geography requires patient_id and county.", call. = FALSE)
  }
  allvax %>%
    dplyr::transmute(patient_id = trimws(as.character(patient_id)),
                     rr_allvax_county = standardize_palau_county(county)) %>%
    dplyr::filter(!is.na(patient_id), nzchar(patient_id)) %>%
    dplyr::group_by(patient_id) %>%
    dplyr::summarise(
      allvax_geography_conflict = dplyr::n_distinct(rr_allvax_county[rr_allvax_county %in% valid_counties]) > 1L,
      rr_allvax_county = {
        values <- unique(rr_allvax_county[rr_allvax_county %in% valid_counties])
        if (length(values) == 1L) values[[1]] else NA_character_
      },
      .groups = "drop"
    )
}

assign_palau_geography <- function(patient, valid_counties) {
  if (!"KOROR" %in% valid_counties) stop("The county workbook must contain KOROR.")
  for (column in c("county", "rr_county", "rr_allvax_county", "clinic")) {
    if (!column %in% names(patient)) patient[[column]] <- NA_character_
  }
  if (!"county_roster" %in% names(patient)) patient$county_roster <- patient$county
  roster <- standardize_palau_county(patient$county_roster)
  routine <- standardize_palau_county(patient$rr_county)
  allvax <- standardize_palau_county(patient$rr_allvax_county)
  clinic <- standardize_palau_county(patient$clinic)
  clinic <- gsub("\\bNGERCHELONG\\b|\\bNGARACHELONG\\b", "NGARCHELONG", clinic)
  clinic <- gsub("\\bNGEREMLENGUI\\b", "NGAREMLENGUI", clinic)
  match_order <- valid_counties[order(nchar(valid_counties), decreasing = TRUE)]
  inferred <- vapply(clinic, function(value) {
    if (is.na(value)) return(NA_character_)
    hits <- match_order[vapply(match_order, function(county) grepl(county, value, fixed = TRUE), logical(1))]
    if (length(hits) == 1L) hits[[1]] else NA_character_
  }, character(1), USE.NAMES = FALSE)
  patient$county <- dplyr::case_when(
    roster %in% valid_counties ~ roster,
    allvax %in% valid_counties ~ allvax,
    routine %in% valid_counties ~ routine,
    inferred %in% valid_counties ~ inferred,
    TRUE ~ "KOROR"
  )
  patient$geography_assignment_source <- dplyr::case_when(
    roster %in% valid_counties ~ "Roster county",
    allvax %in% valid_counties ~ "ALLVAX county",
    routine %in% valid_counties ~ "ROUTINE county",
    inferred %in% valid_counties ~ "County name found in clinic",
    TRUE ~ "Koror default"
  )
  patient
}
