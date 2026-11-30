suppressPackageStartupMessages(library(dplyr))
source("R/report_inputs.R")
source("R/palau_geography.R")

directory <- tempfile("palau-reports-")
dir.create(directory)
files <- c("Roster_0-7_112526.xlsx", "Details_0-7_112526.xlsx",
           "RR_ALL_0-7_ROUTINE_112526.xlsx", "RR_ALL_0-7_ALLVAX_112526.xlsx",
           "RR_ALL_0-7_ROUTINE_101926.xlsx", "RR_ALL_0-7_ALLVAX_101926.xlsx")
invisible(file.create(file.path(directory, files)))
Sys.setFileTime(file.path(directory, files[5:6]), Sys.time() + 3600)
resolved <- resolve_palau_reports(directory)
stopifnot(all(report_date(resolved) == as.Date("2026-11-25")),
          grepl("ROUTINE", resolved[["routine"]]), grepl("ALLVAX", resolved[["allvax"]]))
invisible(file.create(file.path(directory, "RR_ALL_0-7_ALL_VAX_120126.xlsx")))
stopifnot(inherits(try(resolve_palau_reports(directory), silent = TRUE), "try-error"))
unlink(directory, recursive = TRUE)

valid <- c("KOROR", "AIRAI", "PELELIU", "NGAREMLENGUI")
allvax <- data.frame(patient_id = c("all-only", "routine", "blank", "conflict", "conflict", "duplicate", "duplicate"),
                    county = c("Airai", "Peleliu", NA, "Airai", "Koror", "Koror", "Koror"),
                    immunization_recommendations = "INFLUENZA (1)")
lookup <- palau_geography_lookup(allvax, valid)
stopifnot(!"immunization_recommendations" %in% names(lookup), nrow(lookup) == 5)
patients <- data.frame(patient_id = c("all-only", "routine", "blank", "absent", "clinic", "default", "conflict"),
  county = c("UNKNOWN", "Koror", NA, "Airai", NA, NA, "Peleliu"),
  rr_county = c(NA, "Airai", "Peleliu", NA, NA, NA, NA),
  clinic = c(rep(NA, 4), "NGEREMLENGUI clinic", "No county", NA),
  onreminder = c(0L, 1L, 1L, 0L, 0L, 0L, 0L))
mapped <- patients %>% left_join(lookup, by = "patient_id") %>% assign_palau_geography(valid)
stopifnot(nrow(mapped) == nrow(patients), identical(mapped$onreminder, patients$onreminder),
  identical(mapped$county, c("AIRAI", "KOROR", "PELELIU", "AIRAI", "NGAREMLENGUI", "KOROR", "PELELIU")),
  identical(mapped$geography_assignment_source,
            c("ALLVAX county", "Roster county", "ROUTINE county", "Roster county", "County name found in clinic", "Koror default", "Roster county")),
  identical(assign_palau_geography(mapped, valid)$county, mapped$county))
fallbacks <- data.frame(county = c("Airai", NA, "", "UNKNOWN", "ZZ-UNKNOWN-PALAU", "PALAU"),
                        rr_allvax_county = "KOROR", rr_county = "PELELIU")
checked <- assign_palau_geography(fallbacks, valid)
stopifnot(identical(checked$county, c("AIRAI", rep("KOROR", 5))),
          identical(checked$geography_assignment_source, c("Roster county", rep("ALLVAX county", 5))))
cat("Dated file selection, ALLVAX-only mapping, fallback, duplicate and conflict checks passed.\n")
