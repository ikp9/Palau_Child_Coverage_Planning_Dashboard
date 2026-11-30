# Run the complete analysis, Excel exports, and dashboard refresh from the project root.
# The default analysis date comes from the matched reports' MMDDYY filename date.
# To use a different documented cutoff, set options(palau.analysis_date = "YYYY-MM-DD").
run_palau_analysis <- function() {
  if (!requireNamespace("knitr", quietly = TRUE) || !requireNamespace("here", quietly = TRUE)) {
    stop("Run install_packages.R before running the analysis.")
  }
  script <- tempfile("palau-analysis-", fileext = ".R")
  on.exit(unlink(script), add = TRUE)
  knitr::purl(here::here("Palau_Child_Coverage_Outreach_Analysis.Rmd"),
              output = script, documentation = 0L, quiet = TRUE)
  # Parsing UTF-8 directly also works in Windows sessions with an ASCII locale.
  # source(encoding="UTF-8") can otherwise stop at an untranslatable character.
  analysis <- new.env(parent = globalenv())
  eval(parse(script, encoding = "UTF-8"), envir = analysis)
  if (!exists("deid_dataset_file", envir = analysis, inherits = FALSE) ||
      !file.exists(analysis$deid_dataset_file)) stop("Analysis did not produce its patient export.")
  invisible(TRUE)
}

run_palau_analysis()
