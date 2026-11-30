# Select reports by their embedded MMDDYY date, never by copy/modified time.
report_date <- function(path) {
  token <- stringr::str_extract(basename(path), "(?<![0-9])[0-9]{6}(?![0-9])")
  as.Date(token, format = "%m%d%y")
}

latest_dated_file <- function(directory, pattern, description) {
  files <- list.files(directory, pattern = pattern, full.names = TRUE, ignore.case = TRUE)
  files <- files[!startsWith(basename(files), "~$")]
  dates <- report_date(files)
  if (!length(files) || all(is.na(dates))) {
    stop("No dated ", description, " file found in ", directory,
         ". Expected a filename matching: ", pattern, call. = FALSE)
  }
  latest <- files[!is.na(dates) & dates == max(dates, na.rm = TRUE)]
  if (length(latest) != 1L) {
    stop("Multiple ", description, " files have the latest report date: ",
         paste(basename(latest), collapse = ", "), call. = FALSE)
  }
  latest[[1]]
}

resolve_palau_reports <- function(directory) {
  files <- c(
    roster = latest_dated_file(directory, "^Roster.*\\.xlsx$", "roster"),
    detail = latest_dated_file(directory, "^Details.*\\.xlsx$", "patient detail"),
    routine = latest_dated_file(directory, "^RR.*[_ -]ROUTINE([_ -].*)?\\.xlsx$", "ROUTINE reminder/recall"),
    allvax = latest_dated_file(directory, "^RR.*[_ -]ALL_?VAX([_ -].*)?\\.xlsx$", "ALLVAX geography reminder/recall")
  )
  if (length(unique(report_date(files))) != 1L) {
    stop("The latest roster, detail, ROUTINE and ALLVAX reports must share a report date. Selected: ",
         paste(basename(files), collapse = ", "), call. = FALSE)
  }
  files
}

dashboard_analysis_date <- function(patient) {
  if (!"analysis_date" %in% names(patient)) {
    stop("Dashboard data has no analysis_date. Rerun the Palau analysis.", call. = FALSE)
  }
  dates <- unique(as.Date(patient$analysis_date))
  if (length(dates) != 1L || is.na(dates)) {
    stop("Dashboard data must have one non-missing analysis_date.", call. = FALSE)
  }
  dates[[1]]
}
