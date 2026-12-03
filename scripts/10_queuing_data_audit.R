
# =====================================================
# Project: PortStoch
# Script: 10_queuing_data_audit.R
# Purpose: AIS Data Audit for Queuing Theory
# =====================================================

library(DBI)
library(duckdb)
library(data.table)

dir.create(
  "results/queuing",
  recursive = TRUE,
  showWarnings = FALSE
)

run_queue_audit <- function() {
  
  start_time <- Sys.time()
  
  stopifnot(
    file.exists("data/processed/portstoch.duckdb")
  )
  
  con <- dbConnect(
    duckdb(),
    dbdir = "data/processed/portstoch.duckdb",
    read_only = TRUE
  )
  
  on.exit(
    dbDisconnect(con, shutdown = TRUE),
    add = TRUE
  )
  
  dbExecute(con, "SET threads = 2")
  dbExecute(con, "SET memory_limit = '2GB'")
  dbExecute(con, "SET TimeZone = 'UTC'")
  
  cat("\n====================================\n")
  cat("PORTSTOCH QUEUING DATA AUDIT\n")
  cat("====================================\n")
  
  # ---------------------------------------------------
  # 1. Database schema verification
  # ---------------------------------------------------
  
  cat("\nSTEP 1: Verifying database schema...\n")
  
  schema <- dbGetQuery(
    con,
    "DESCRIBE ais_valid"
  )
  
  print(schema)
  
  required_columns <- c(
    "mmsi",
    "ts",
    "port",
    "mode",
    "source_era"
  )
  
  stopifnot(
    all(required_columns %in% schema$column_name)
  )
  
  fwrite(
    schema,
    "results/queuing/ais_schema.csv"
  )
  
  cat("\nDatabase schema verified successfully.\n")
  
  # ---------------------------------------------------
  # 2. Operational mode audit
  # ---------------------------------------------------
  
  cat("\nSTEP 2: Auditing operational modes...\n")
  
  modes <- dbGetQuery(
    con,
    "
    SELECT
      port,
      source_era,
      mode,
      COUNT(*) AS observations,
      COUNT(DISTINCT mmsi) AS unique_vessels,
      MIN(ts) AS first_observation,
      MAX(ts) AS last_observation
    FROM ais_valid
    GROUP BY port, source_era, mode
    ORDER BY port, source_era, mode
    "
  )
  
  print(modes)
  
  fwrite(
    modes,
    "results/queuing/operational_mode_audit.csv"
  )
  
  cat("\nOperational mode audit completed.\n")
  
  # ---------------------------------------------------
  # 3. Pilot dataset extraction
  # January 2025
  # ---------------------------------------------------
  
  cat("\nSTEP 3: Extracting pilot AIS dataset...\n")
  
  dbExecute(
    con,
    "
    CREATE TEMP TABLE queue_pilot AS
    SELECT
      mmsi,
      port,
      ts,
      mode,
      source_era
    FROM ais_valid
    WHERE ts >= TIMESTAMP '2025-01-01'
      AND ts < TIMESTAMP '2025-02-01'
    "
  )
  
  pilot_summary <- dbGetQuery(
    con,
    "
    SELECT
      port,
      COUNT(*) AS observations,
      COUNT(DISTINCT mmsi) AS unique_vessels,

      COUNT(*) FILTER (
        WHERE mode = 'anchor'
      ) AS anchor_observations,

      COUNT(*) FILTER (
        WHERE mode = 'berth'
      ) AS berth_observations,

      COUNT(*) FILTER (
        WHERE mode = 'transit'
      ) AS transit_observations,

      COUNT(*) FILTER (
        WHERE mode = 'manoeuvre'
      ) AS manoeuvre_observations,

      COUNT(*) FILTER (
        WHERE mode = 'unknown_hoteling'
      ) AS unknown_observations

    FROM queue_pilot
    GROUP BY port
    ORDER BY port
    "
  )
  
  print(pilot_summary)
  
  stopifnot(nrow(pilot_summary) > 0)
  
  fwrite(
    pilot_summary,
    "results/queuing/pilot_port_summary.csv"
  )
  
  cat("\nPilot dataset extracted successfully.\n")
  
  # ---------------------------------------------------
  # 4. Duplicate timestamp audit
  # ---------------------------------------------------
  
  cat("\nSTEP 4: Auditing duplicate timestamps...\n")
  
  duplicates <- dbGetQuery(
    con,
    "
    SELECT
      port,
      COUNT(*) AS duplicate_groups,
      SUM(n - 1) AS excess_records,

      COUNT(*) FILTER (
        WHERE mode_count > 1
      ) AS conflicting_mode_groups

    FROM (
      SELECT
        port,
        mmsi,
        ts,
        COUNT(*) AS n,
        COUNT(DISTINCT mode) AS mode_count

      FROM queue_pilot

      GROUP BY port, mmsi, ts

      HAVING COUNT(*) > 1

    ) AS duplicate_data

    GROUP BY port
    ORDER BY port
    "
  )
  
  # Include ports with zero duplicate groups
  
  duplicates <- merge(
    data.table(port = pilot_summary$port),
    as.data.table(duplicates),
    by = "port",
    all.x = TRUE
  )
  
  for (column in setdiff(names(duplicates), "port")) {
    
    set(
      duplicates,
      which(is.na(duplicates[[column]])),
      column,
      0
    )
  }
  
  print(duplicates)
  
  fwrite(
    duplicates,
    "results/queuing/duplicate_timestamp_audit.csv"
  )
  
  # ---------------------------------------------------
  # 5. Clean pilot observations
  # ---------------------------------------------------
  
  cat("\nSTEP 5: Cleaning pilot observations...\n")
  
  dbExecute(
    con,
    "
    CREATE TEMP TABLE queue_pilot_clean AS

    SELECT
      port,
      mmsi,
      ts,

      CASE
        WHEN COUNT(DISTINCT mode) = 1
        THEN MIN(mode)
        ELSE 'conflict'
      END AS mode

    FROM queue_pilot

    GROUP BY port, mmsi, ts
    "
  )
  
  cleaning_summary <- dbGetQuery(
    con,
    "
    SELECT
      port,
      COUNT(*) AS cleaned_observations,

      COUNT(*) FILTER (
        WHERE mode = 'conflict'
      ) AS conflicting_observations

    FROM queue_pilot_clean

    GROUP BY port
    ORDER BY port
    "
  )
  
  print(cleaning_summary)
  
  pilot_summary <- merge(
    pilot_summary,
    cleaning_summary,
    by = "port",
    all.x = TRUE
  )
  
  fwrite(
    pilot_summary,
    "results/queuing/pilot_port_summary.csv"
  )
  
  cat("\nPilot cleaning completed.\n")
  
  # ---------------------------------------------------
  # 6. AIS observation intervals
  # ---------------------------------------------------
  
  cat("\nSTEP 6: Calculating AIS observation gaps...\n")
  
  dbExecute(
    con,
    "
    CREATE TEMP TABLE queue_intervals AS

    SELECT
      port,
      mmsi,
      ts,
      mode,

      LAG(mode) OVER w AS previous_mode,

      EPOCH(
        ts - LAG(ts) OVER w
      ) / 60.0 AS gap_minutes

    FROM queue_pilot_clean

    WINDOW w AS (
      PARTITION BY port, mmsi
      ORDER BY ts
    )
    "
  )
  
  gaps <- dbGetQuery(
    con,
    "
    SELECT
      port,

      COUNT(*) AS intervals,

      AVG(gap_minutes) AS mean_gap_minutes,

      MEDIAN(gap_minutes) AS median_gap_minutes,

      QUANTILE_CONT(
        gap_minutes, 0.90
      ) AS p90_gap_minutes,

      QUANTILE_CONT(
        gap_minutes, 0.95
      ) AS p95_gap_minutes,

      QUANTILE_CONT(
        gap_minutes, 0.99
      ) AS p99_gap_minutes,

      COUNT(*) FILTER (
        WHERE gap_minutes > 60
      ) AS gaps_over_one_hour,

      COUNT(*) FILTER (
        WHERE gap_minutes > 360
      ) AS gaps_over_six_hours,

      COUNT(*) FILTER (
        WHERE gap_minutes > 1440
      ) AS gaps_over_one_day

    FROM queue_intervals

    WHERE gap_minutes > 0

    GROUP BY port
    ORDER BY port
    "
  )
  
  print(gaps)
  
  fwrite(
    gaps,
    "results/queuing/ais_gap_statistics.csv"
  )
  
  cat("\nObservation gap analysis completed.\n")
  
  # ---------------------------------------------------
  # 7. Operational mode transitions
  # ---------------------------------------------------
  
  cat("\nSTEP 7: Analyzing mode transitions...\n")
  
  transitions <- dbGetQuery(
    con,
    "
    SELECT
      port,

      previous_mode AS from_mode,

      mode AS to_mode,

      COUNT(*) AS observed_transitions,

      MEDIAN(
        gap_minutes
      ) AS median_gap_minutes

    FROM queue_intervals

    WHERE previous_mode IS NOT NULL

      AND previous_mode <> mode

      AND previous_mode <> 'conflict'

      AND mode <> 'conflict'

      AND gap_minutes > 0

      AND gap_minutes <= 60

    GROUP BY port, previous_mode, mode

    ORDER BY port, observed_transitions DESC
    "
  )
  
  print(transitions)
  
  fwrite(
    transitions,
    "results/queuing/observed_mode_transitions.csv"
  )
  
  # ---------------------------------------------------
  # 8. Final audit report
  # ---------------------------------------------------
  
  elapsed <- difftime(
    Sys.time(),
    start_time,
    units = "mins"
  )
  
  cat("\n====================================\n")
  cat("PORTSTOCH QUEUING AUDIT FINAL REPORT\n")
  cat("====================================\n")
  
  cat(
    "\nPorts in pilot:",
    nrow(pilot_summary),
    "\n"
  )
  
  cat(
    "Pilot observations:",
    sum(as.numeric(pilot_summary$observations)),
    "\n"
  )
  
  cat(
    "Cleaned observations:",
    sum(as.numeric(
      pilot_summary$cleaned_observations
    )),
    "\n"
  )
  
  cat(
    "Execution time:",
    round(as.numeric(elapsed), 2),
    "minutes\n"
  )
  
  cat(
    "\nResults saved in results/queuing/\n"
  )
  
  print(
    list.files("results/queuing")
  )
  
  cat("\n====================================\n")
  cat("QUEUING DATA AUDIT COMPLETED SUCCESSFULLY\n")
  cat("====================================\n")
}

run_queue_audit()
