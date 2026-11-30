# Palau Child Coverage Planning Dashboard
Palau child coverage assessment and vaccination planning.

## Refresh the analysis

Place a matched set of reports in `data/Raw Patient Data/`:

- `Roster_0-7_MMDDYY.xlsx`
- `Details_0-7_MMDDYY.xlsx`
- `RR_ALL_0-7_ROUTINE_MMDDYY.xlsx`
- `RR_ALL_0-7_ALLVAX_MMDDYY.xlsx` (`ALL_VAX` is also accepted)

Run `source("RUN_ANALYSIS.R")` from this project, or knit
`Palau_Child_Coverage_Outreach_Analysis.Rmd`. The runner executes the full
analysis, patient and summary Excel exports, dashboard CSV preparation, and
community priority workbook. Restart the app with `shiny::runApp()` afterward.
Files are selected by the date in their names, not modified time. The latest
report of each type must have the same date; ambiguous or incomplete sets
produce an error rather than mixing extracts.

Age and vaccination recency use that report date. For a documented alternative
cutoff, set `options(palau.analysis_date = "YYYY-MM-DD")` before the run.
Every dashboard page displays **Data as of [date]**, taken from the exported
`analysis_date`. Output filenames retain the run date; rerunning on the same
day replaces those outputs. Keep older dated outputs for history.

## Reminder/recall and county mapping

Only **ROUTINE** sets `onreminder` and supplies recommendation text and routine
vaccine/product needs. **ALLVAX** contributes county information only, including
for children absent from ROUTINE. It cannot add reminder flags or vaccine
recommendations. Active roster membership and the 2–83-month cohort are retained.
The existing Palau MMR eligibility supplement remains in the needs tables and
patient master list; reminder membership never changes the coverage definition.

Mapping preserves a valid roster county. Only when the roster county is missing,
unknown, or invalid does it use ALLVAX, then ROUTINE, then clinic name inference.
If none resolves, the existing Koror default is retained.
Palau continues to use county geography; there is no village-level source in
this workflow. Original roster/ROUTINE/ALLVAX counties and assignment sources
remain available in analytic data and geography QA. Conflicting ALLVAX county
rows fall back to the remaining sources rather than duplicating children.

## Vaccination planning and priority

**Vaccination Planning** replaces Outreach planner and Scenario comparison.
County and age selections apply to its child/reminder cards, reminder map,
vaccine needs and product needs. Reminder counts always use ROUTINE membership.
The coverage page focuses on coverage; Community Profile retains county details.

Priority follows FSM/RMI:

- Individual risk: 20 points for non-MMR overdue, 55 for MMR overdue, and up to
  25 for months since vaccination divided by 36. MMR-ineligible children have no
  MMR contribution; missing vaccination dates receive the maximum time component.
- Community patient risk: 60% median individual score, 20% 75th percentile, and
  20% percentage of children scoring at least 70.
- Final score: 90% patient risk, 5% density-adjusted transmission potential, and
  5% high-risk child burden. Access/remoteness is excluded.
- High: above the upper score tertile, overall UTD below 30%, or MMR UTD below
  50%. Otherwise, Moderate is above the lower tertile, with Low below it.
- High rows with 10 or fewer children become Moderate, with their scores retained.
  Rankings list High, Moderate, then Low; these reduced rows follow other Moderate
  rows. Each block uses descending scores and minimum-rank ties. Unknown rows
  with more than 30 children are High for data-quality review. Other Unknown rows
  follow the same rules. All applicable quality flags are retained.

All 16 counties remain available, including counties with no analytic children.
Those counties have blank coverage, scores and ranks. Scores are relative
planning measures, not validated outbreak probabilities.

Every preparation run creates `data/Analytic Code Output/Community Priority
Score_MMDDYY.xlsx`, matching the FSM/RMI column order and Definitions sheet.
It contains aggregate county results, typed percentages, frozen headers, filters,
reviewed ranks and data-quality flags. The overview's **Export community priority
scores (Excel)** button exports all counties regardless of the page filters.
`R/prepare_data.R` can also be run directly against the newest dated Dataset 2
export; the full analysis passes its exact output to preparation.

## Validation

From the project root after a refresh, run:

```r
source("tests/test_priority.R")
source("tests/test_reminder_geography.R")
source("tests/test_pipeline.R")
source("tests/test_app.R")
```

Checks cover file selection, ALLVAX-only children, mapping fallbacks, score and
review thresholds, ranking ties, source-to-output reconciliation, Excel columns
and values, Shiny outputs, age/county filters, and empty selections. Run refreshes
and validation sequentially, with the app stopped, to avoid Windows file locks.

## Map backgrounds and publishing

All maps use OpenStreetMap background tiles over HTTPS and do not require
an API key. The shared `add_dashboard_basemap()` helper in `app.R` sets the tile
URL and visible attribution. Vaccination markers are separate from these tiles.

The previous CARTO Positron basemap now requires an API key, which caused the
"API key required" background on published dashboards. Republish the updated
app to apply the fix, then reload the published dashboard.

Viewers need network access to `tile.openstreetmap.org`. Keep attribution visible
and follow the [OpenStreetMap tile usage policy](https://operations.osmfoundation.org/policies/tiles/).
The public tile service is best-effort; high-volume deployments should use a
dedicated tile service by updating the shared helper.

#Updates 8/24/26 - AT
Added telephone, cell phone to dataset and enhanced reminder/recall
