
# =====================================================
# Project: PortStoch
# File: 06_monthly_preprocessing.R
# Monthly preprocessing and data quality correction
# =====================================================

library(data.table)
library(lubridate)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create("results", showWarnings = FALSE)

# -----------------------------------------------------
# 1. Load monthly dwell datasets
# -----------------------------------------------------

dwell_old <- fread(
  "data/raw/monthly_dwell_2009_2014.csv"
)

dwell_new <- fread(
  "data/raw/monthly_dwell_2015_2025.csv"
)

dwell_old[, SourceEra := "FGDB"]
dwell_new[, SourceEra := "CSV"]

dwell <- rbindlist(
  list(dwell_old, dwell_new),
  use.names = TRUE,
  fill = TRUE
)

dwell[, Date := as.IDate(
  paste0(YearMonth, "-01")
)]

# -----------------------------------------------------
# 2. Load vessel operational data
# -----------------------------------------------------

mode_old <- fread(
  "data/raw/monthly_mode_time_2009_2014.csv"
)

mode_new <- fread(
  "data/raw/monthly_mode_time_2015_2025.csv"
)

mode_old[, SourceEra := "FGDB"]
mode_new[, SourceEra := "CSV"]

mode_data <- rbindlist(
  list(mode_old, mode_new),
  use.names = TRUE,
  fill = TRUE
)

mode_data[, Date := as.IDate(
  paste0(YearMonth, "-01")
)]

stopifnot(!anyNA(dwell$Date))
stopifnot(!anyNA(mode_data$Date))

original_rows <- nrow(mode_data)

# -----------------------------------------------------
# 3. Remove exact duplicate rows
# -----------------------------------------------------

dwell_duplicates <- sum(duplicated(dwell))
mode_duplicates <- sum(duplicated(mode_data))

dwell <- unique(dwell)
mode_data <- unique(mode_data)

# -----------------------------------------------------
# 4. Validate numerical duration columns
# -----------------------------------------------------

duration_cols <- c(
  "anchor_hours",
  "berth_hours",
  "manoeuvre_hours",
  "transit_hours",
  "unknown_hoteling_hours",
  "total_mode_hours"
)

stopifnot(
  all(duration_cols %in% names(mode_data))
)

stopifnot(
  all(sapply(
    mode_data[, ..duration_cols],
    function(x) all(is.finite(x) & x >= 0)
  ))
)

# -----------------------------------------------------
# 5. Identify invalid MMSI records
# -----------------------------------------------------

invalid_mmsi <- mode_data[
  is.na(MMSI) |
    MMSI < 100000000 |
    MMSI > 999999999 |
    MMSI != floor(MMSI)
]

fwrite(
  invalid_mmsi,
  "results/invalid_mmsi_records.csv"
)

mode_data <- mode_data[
  !is.na(MMSI) &
    MMSI >= 100000000 &
    MMSI <= 999999999 &
    MMSI == floor(MMSI)
]

cat(
  "\nInvalid MMSI records quarantined:",
  nrow(invalid_mmsi), "\n"
)

# -----------------------------------------------------
# 6. Identify conflicting duplicate keys
# -----------------------------------------------------

duplicate_keys <- mode_data[, .N,
                            by = .(MMSI, Port, Date)
][N > 1]

conflicting_records <- mode_data[
  duplicate_keys[, .(MMSI, Port, Date)],
  on = .(MMSI, Port, Date),
  nomatch = 0
]

fwrite(
  duplicate_keys,
  "results/remaining_duplicate_keys.csv"
)

fwrite(
  conflicting_records,
  "results/quarantined_conflicting_records.csv"
)

# Temporarily exclude conflicting groups
# Do not sum or arbitrarily select records

mode_data <- mode_data[
  !duplicate_keys[, .(MMSI, Port, Date)],
  on = .(MMSI, Port, Date)
]

cat(
  "\nConflicting groups quarantined:",
  nrow(duplicate_keys), "\n"
)

cat(
  "Conflicting records quarantined:",
  nrow(conflicting_records), "\n"
)

# -----------------------------------------------------
# 7. Verify unique composite keys
# -----------------------------------------------------

stopifnot(
  anyDuplicated(
    dwell[, .(Port, Date)]
  ) == 0
)

stopifnot(
  anyDuplicated(
    mode_data[, .(MMSI, Port, Date)]
  ) == 0
)

stopifnot(
  original_rows ==
    mode_duplicates +
    nrow(invalid_mmsi) +
    nrow(conflicting_records) +
    nrow(mode_data)
)

cat("\nComposite key validation successful\n")

# -----------------------------------------------------
# 8. Monthly port-level aggregation
# -----------------------------------------------------

monthly <- mode_data[, .(
  
  ObservedVessels = uniqueN(MMSI),
  
  TotalAnchorHours = sum(anchor_hours),
  
  TotalBerthHours = sum(berth_hours),
  
  TotalManoeuvreHours = sum(manoeuvre_hours),
  
  TotalTransitHours = sum(transit_hours),
  
  UnknownHotelingHours = sum(
    unknown_hoteling_hours
  ),
  
  TotalModeHours = sum(total_mode_hours),
  
  MeanAnchorHours = mean(anchor_hours),
  
  MeanBerthHours = mean(berth_hours),
  
  AnchoringVessels = uniqueN(
    MMSI[anchor_hours > 0]
  ),
  
  BerthingVessels = uniqueN(
    MMSI[berth_hours > 0]
  )
  
), by = .(Port, Date, SourceEra)]

# -----------------------------------------------------
# 9. Feature engineering
# -----------------------------------------------------

monthly[, DaysInMonth := days_in_month(Date)]

monthly[, AnchorShipDays :=
          TotalAnchorHours / 24]

monthly[, BerthShipDays :=
          TotalBerthHours / 24]

monthly[, AnchorageRatio := fifelse(
  TotalAnchorHours + TotalBerthHours > 0,
  TotalAnchorHours /
    (TotalAnchorHours + TotalBerthHours),
  NA_real_
)]

monthly[, MeanAnchoredOccupancy :=
          TotalAnchorHours / (24 * DaysInMonth)]

monthly[, MeanBerthOccupancy :=
          TotalBerthHours / (24 * DaysInMonth)]

monthly[, AnchoringPercentage :=
          100 * AnchoringVessels / ObservedVessels]

# -----------------------------------------------------
# 10. Integrate dwell and operational datasets
# -----------------------------------------------------

final_data <- merge(
  monthly,
  dwell,
  by = c("Port", "Date", "SourceEra"),
  all = TRUE
)

# -----------------------------------------------------
# 11. Flag months affected by data quality issues
# -----------------------------------------------------

quarantined <- rbindlist(
  list(invalid_mmsi, conflicting_records),
  use.names = TRUE,
  fill = TRUE
)

affected_months <- quarantined[, .(
  
  QuarantinedRecords = .N,
  
  ExcludedAnchorHours = sum(anchor_hours),
  
  ExcludedBerthHours = sum(berth_hours)
  
), by = .(Port, Date)]

final_data <- merge(
  final_data,
  affected_months,
  by = c("Port", "Date"),
  all.x = TRUE
)

final_data[
  is.na(QuarantinedRecords),
  QuarantinedRecords := 0L
]

final_data[
  is.na(ExcludedAnchorHours),
  ExcludedAnchorHours := 0
]

final_data[
  is.na(ExcludedBerthHours),
  ExcludedBerthHours := 0
]

final_data[, DataQualityFlag := fifelse(
  QuarantinedRecords > 0,
  "Affected",
  "No quarantined records"
)]

setorder(final_data, Port, Date)

# -----------------------------------------------------
# 12. Historical coverage
# -----------------------------------------------------

coverage <- final_data[, .(
  
  Months = uniqueN(Date),
  
  Start = min(Date),
  
  End = max(Date),
  
  MissingMonths = length(setdiff(
    seq(
      as.Date("2009-01-01"),
      as.Date("2025-12-01"),
      by = "month"
    ),
    as.Date(Date)
  )),
  
  AffectedMonths = sum(
    DataQualityFlag == "Affected"
  )
  
), by = Port]

# -----------------------------------------------------
# 13. Save processed datasets
# -----------------------------------------------------

fwrite(
  dwell,
  "data/processed/complete_monthly_dwell.csv"
)

fwrite(
  mode_data,
  "data/processed/complete_vessel_mode_data.csv"
)

fwrite(
  final_data,
  "data/processed/portstoch_monthly.csv"
)

fwrite(
  coverage,
  "results/port_coverage_report.csv"
)

fwrite(
  affected_months,
  "results/affected_months_report.csv"
)

# -----------------------------------------------------
# 14. Generate preprocessing report
# -----------------------------------------------------

report <- data.table(
  
  Metric = c(
    "Original vessel mode rows",
    "Exact duplicate rows removed",
    "Invalid MMSI rows quarantined",
    "Conflicting groups quarantined",
    "Conflicting rows quarantined",
    "Final clean vessel mode rows",
    "Integrated monthly rows",
    "Integrated monthly columns",
    "Affected port-months"
  ),
  
  Value = c(
    original_rows,
    mode_duplicates,
    nrow(invalid_mmsi),
    nrow(duplicate_keys),
    nrow(conflicting_records),
    nrow(mode_data),
    nrow(final_data),
    ncol(final_data),
    nrow(affected_months)
  )
)

fwrite(
  report,
  "results/preprocessing_report.csv"
)

missing_report <- data.table(
  Column = names(final_data),
  Missing = colSums(is.na(final_data))
)

fwrite(
  missing_report,
  "results/processed_missing_values.csv"
)

# -----------------------------------------------------
# 15. Final results
# -----------------------------------------------------

cat("\n====================================\n")
cat("FINAL PREPROCESSING REPORT\n")
cat("====================================\n")

print(report)

cat("\nPORT COVERAGE\n")
print(coverage)

cat("\nMISSING VALUES\n")
print(missing_report)

cat(
  "\nData retention percentage:",
  round(nrow(mode_data) / original_rows * 100, 4),
  "%\n"
)

cat("\nMONTHLY PREPROCESSING COMPLETED SUCCESSFULLY\n")
