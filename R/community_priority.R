# FSM/RMI scoring and program review rules, applied to Palau counties.
rank_reviewed_communities <- function(community, downgraded) {
  # Rank reviewed categories first, then score. Reviewed small communities form
  # a separate bottom block within Moderate; ties share the minimum rank.
  community$priority_score_rank<-rank(-community$priority_score,ties.method="min",na.last="keep")
  community$priority_rank<-rep(NA_real_,nrow(community))
  offset<-0L
  for(level in c("High","Moderate","Low")) {
    for(bottom in if(level=="Moderate")c(FALSE,TRUE) else FALSE) {
      in_bottom<-!is.na(downgraded) & downgraded
      rows<-which(!is.na(community$priority_score) &
        as.character(community$priority_group)==level &
        (if(level=="Moderate")in_bottom==bottom else TRUE))
      community$priority_rank[rows]<-offset+rank(-community$priority_score[rows],ties.method="min")
      offset<-offset+length(rows)
    }
  }
  community
}

apply_community_priority <- function(communities) {
  required <- c("community_patient_risk_component", "transmission_component", "burden_component",
                "utd_coverage", "mmr_coverage", "county", "region", "child_population")
  missing <- setdiff(required, names(communities))
  if (length(missing)) stop("Missing priority fields: ", paste(missing, collapse = ", "))
  if (anyNA(communities$child_population) || any(communities$child_population < 0)) {
    stop("Child counts must be non-missing and non-negative.")
  }
  communities$priority_score <- round(
    0.90 * communities$community_patient_risk_component +
      0.05 * communities$transmission_component +
      0.05 * communities$burden_component,
    1
  )
  # Keep all 16 counties in selectors; counties without children are unscored.
  communities$priority_score[communities$child_population == 0] <- NA_real_
  communities$priority_rank <- rank(
    -communities$priority_score, ties.method = "min", na.last = "keep"
  )
  cutpoints <- if (all(is.na(communities$priority_score))) c(NA_real_, NA_real_) else quantile(
    communities$priority_score, c(1 / 3, 2 / 3),
    na.rm = TRUE, names = FALSE
  )
  high <- communities$priority_score > cutpoints[2] |
    communities$utd_coverage < 30 | communities$mmr_coverage < 50
  moderate <- communities$priority_score > cutpoints[1]
  # Missing coverage cannot trigger a coverage override.
  high[is.na(high)] <- FALSE
  moderate[is.na(moderate)] <- FALSE
  level <- ifelse(high, "High", ifelse(moderate, "Moderate", "Low"))
  level[is.na(communities$priority_score)] <- NA_character_
  communities$priority_group_before_review <- factor(
    level, levels = c("Low", "Moderate", "High"), ordered = TRUE
  )
  county_key <- toupper(trimws(as.character(communities$county)))
  unknown <- is.na(county_key) | county_key %in% c("", "NA", "N/A", "MISSING") |
    grepl("(^|[^A-Z])UNKNOWN([^A-Z]|$)", county_key)
  review_required <- unknown & !is.na(communities$child_population) & communities$child_population > 30
  small_high <- !is.na(level) & level == "High" &
    !is.na(communities$child_population) & communities$child_population <= 10
  level[small_high] <- "Moderate"
  level[review_required] <- "High"
  communities$small_denominator <- communities$child_population <= 10
  communities$county_unknown <- unknown
  flags <- if ("data_quality_flag" %in% names(communities)) as.character(communities$data_quality_flag) else rep("Ready", nrow(communities))
  communities$data_quality_flag <- vapply(seq_len(nrow(communities)), function(i) {
    items <- trimws(strsplit(flags[i], ";", fixed = TRUE)[[1]])
    items <- items[!is.na(items) & nzchar(items) & !items %in% c("Ready", "Small denominator", "Data quality review required")]
    if (!is.na(communities$child_population[i]) && communities$child_population[i] <= 10) items <- c(items, "Small denominator")
    if (review_required[i]) items <- c(items, "Data quality review required")
    if (length(items)) paste(unique(items), collapse = "; ") else "Ready"
  }, character(1))

  communities$priority_group <- factor(
    level, levels = c("Low", "Moderate", "High"), ordered = TRUE
  )
  communities <- rank_reviewed_communities(communities, small_high)
  communities[order(communities$priority_rank, communities$region, communities$county), ]
}
