
# =====================================================
# Project: PortStoch
# Script: 11_vessel_event_reconstruction.R
# Purpose: Reconstruct AIS operational episodes
# =====================================================

library(DBI)
library(duckdb)
library(data.table)
library(ggplot2)

dir.create(
  "results/queuing",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "plots/queuing",
  recursive = TRUE,
  showWarnings = FALSE
)

run_reconstruction <- function() {
  
  start_time <- Sys.time()
  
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
  cat("PORTSTOCH VESSEL EVENT RECONSTRUCTION\n")
  cat("====================================\n")
  
  # STEP 1: Extract and deduplicate pilot data
  
  cat("\nSTEP 1: Preparing AIS observations...\n")
  
  dbExecute(con, "
    CREATE TEMP TABLE pilot_clean AS
    SELECT
      port,
      mmsi,
      ts,
      CASE
        WHEN COUNT(DISTINCT mode) = 1
        THEN MIN(mode)
        ELSE 'conflict'
      END AS mode
    FROM ais_valid
    WHERE ts >= TIMESTAMP '2025-01-01'
      AND ts < TIMESTAMP '2025-02-01'
    GROUP BY port, mmsi, ts
  ")
  
  # STEP 2: Calculate consecutive observation gaps
  
  cat("\nSTEP 2: Calculating observation intervals...\n")
  
  dbExecute(con, "
    CREATE TEMP TABLE pilot_ordered AS
    SELECT
      *,
      LAG(ts) OVER w AS previous_ts,
      LAG(mode) OVER w AS previous_mode,
      EPOCH(ts - LAG(ts) OVER w) / 60.0
        AS gap_minutes
    FROM pilot_clean
    WINDOW w AS (
      PARTITION BY port, mmsi
      ORDER BY ts
    )
  ")
  
  # STEP 3: Episode reconstruction function
  
  build_episodes <- function(threshold) {
    
    query <- sprintf("
      WITH marked AS (
        SELECT *,
          CASE
            WHEN previous_ts IS NULL THEN 1
            WHEN gap_minutes > %f THEN 1
            WHEN mode = 'conflict' THEN 1
            WHEN previous_mode = 'conflict' THEN 1
            ELSE 0
          END AS new_segment
        FROM pilot_ordered
      ),

      segmented AS (
        SELECT *,
          SUM(new_segment) OVER (
            PARTITION BY port, mmsi
            ORDER BY ts
            ROWS UNBOUNDED PRECEDING
          ) AS segment_id
        FROM marked
      ),

      numbered AS (
        SELECT *,
          SUM(
            CASE
              WHEN new_segment = 1 THEN 1
              WHEN previous_mode <> mode THEN 1
              ELSE 0
            END
          ) OVER (
            PARTITION BY port, mmsi
            ORDER BY ts
            ROWS UNBOUNDED PRECEDING
          ) AS episode_id
        FROM segmented
      ),

      episodes AS (
        SELECT
          port,
          mmsi,
          segment_id,
          episode_id,
          mode,
          MIN(ts) AS start_time,
          MAX(ts) AS last_time,
          COUNT(*) AS observations,
          EPOCH(MAX(ts) - MIN(ts)) / 3600.0
            AS duration_hours
        FROM numbered
        GROUP BY
          port, mmsi, segment_id,
          episode_id, mode
      )

      SELECT *,
        LAG(mode) OVER w AS previous_mode,
        LEAD(mode) OVER w AS next_mode,
        LAG(last_time) OVER w AS previous_end,
        LEAD(start_time) OVER w AS next_start
      FROM episodes
      WINDOW w AS (
        PARTITION BY port, mmsi, segment_id
        ORDER BY episode_id
      )
      ORDER BY port, mmsi, episode_id
    ", threshold)
    
    episodes <- as.data.table(
      dbGetQuery(con, query)
    )
    
    episodes[, gap_threshold := threshold]
    
    episodes[, left_censored :=
               is.na(previous_mode)]
    
    episodes[, right_censored :=
               is.na(next_mode)]
    
    episodes[, complete_episode :=
               !left_censored &
               !right_censored &
               mode != "conflict" &
               observations >= 2 &
               duration_hours > 0
    ]
    
    episodes[, duration_upper_hours :=
               as.numeric(
                 difftime(
                   next_start,
                   previous_end,
                   units = "hours"
                 )
               )
    ]
    
    return(episodes)
  }
  
  # STEP 4: Primary reconstruction
  
  cat("\nSTEP 3: Reconstructing episodes...\n")
  
  events <- build_episodes(60)
  
  stopifnot(nrow(events) > 0)
  stopifnot(all(events$duration_hours >= 0))
  
  fwrite(
    events,
    "results/queuing/vessel_operational_episodes.csv"
  )
  
  # STEP 5: Extract anchorage and berth episodes
  
  cat("\nSTEP 4: Extracting waiting and service episodes...\n")
  
  waiting <- events[
    mode == "anchor" &
      complete_episode == TRUE
  ]
  
  service <- events[
    mode == "berth" &
      complete_episode == TRUE
  ]
  
  fwrite(
    waiting,
    "results/queuing/anchorage_events.csv"
  )
  
  fwrite(
    service,
    "results/queuing/berth_service_events.csv"
  )
  
  # STEP 6: Link observed anchor-to-berth journeys
  # Allow intermediate manoeuvre episodes only.
  # Unknown modes, transit and gaps break the link.
  
  cat("\nSTEP 5: Linking waiting and service events...\n")
  
  journeys <- copy(events[
    mode != "manoeuvre"
  ])
  
  setorder(
    journeys,
    port,
    mmsi,
    segment_id,
    episode_id
  )
  
  journeys[, `:=`(
    following_mode = shift(mode, type = "lead"),
    service_start = shift(start_time, type = "lead"),
    service_end = shift(last_time, type = "lead"),
    service_hours = shift(
      duration_hours,
      type = "lead"
    ),
    service_complete = shift(
      complete_episode,
      type = "lead"
    )
  ), by = .(port, mmsi, segment_id)]
  
  linked <- journeys[
    mode == "anchor" &
      following_mode == "berth" &
      complete_episode == TRUE &
      service_complete == TRUE
  ]
  
  linked[, waiting_hours :=
           as.numeric(
             difftime(
               service_start,
               start_time,
               units = "hours"
             )
           )
  ]
  
  linked[, anchorage_hours := duration_hours]
  
  linked[, total_observed_hours :=
           waiting_hours + service_hours
  ]
  
  linked <- linked[
    waiting_hours > 0 &
      service_hours > 0
  ]
  
  fwrite(
    linked,
    "results/queuing/linked_waiting_service_events.csv"
  )
  
  # STEP 7: Port-wise event summary
  
  cat("\nSTEP 6: Generating port-wise summary...\n")
  
  summary <- events[, .(
    total_episodes = .N,
    
    unique_vessels = uniqueN(mmsi),
    
    anchor_episodes = sum(mode == "anchor"),
    
    berth_episodes = sum(mode == "berth"),
    
    complete_anchor_episodes = sum(
      mode == "anchor" & complete_episode
    ),
    
    complete_berth_episodes = sum(
      mode == "berth" & complete_episode
    ),
    
    unknown_episodes = sum(
      mode == "unknown_hoteling"
    ),
    
    censored_episodes = sum(
      left_censored | right_censored
    )
  ), by = port]
  
  linked_summary <- linked[, .(
    linked_events = .N,
    mean_waiting_hours = mean(waiting_hours),
    median_waiting_hours = median(waiting_hours),
    mean_service_hours = mean(service_hours)
  ), by = port]
  
  summary <- merge(
    summary,
    linked_summary,
    by = "port",
    all.x = TRUE
  )
  
  summary[
    is.na(linked_events),
    linked_events := 0L
  ]
  
  # Missing durations remain NA, not zero.
  
  summary[, queue_candidate :=
            complete_anchor_episodes > 0 &
            complete_berth_episodes > 0 &
            linked_events > 0
  ]
  
  print(summary)
  
  fwrite(
    summary,
    "results/queuing/vessel_event_summary.csv"
  )
  
  # STEP 8: Gap threshold sensitivity analysis
  
  cat("\nSTEP 7: Running sensitivity analysis...\n")
  
  sensitivity <- rbindlist(
    lapply(c(15, 30, 60), function(gap) {
      
      temp <- if (gap == 60) {
        events
      } else {
        build_episodes(gap)
      }
      
      temp[, .(
        threshold_minutes = gap,
        
        total_episodes = .N,
        
        complete_anchor_events = sum(
          mode == "anchor" & complete_episode
        ),
        
        complete_berth_events = sum(
          mode == "berth" & complete_episode
        ),
        
        censored_events = sum(
          left_censored | right_censored
        )
      ), by = port]
    })
  )
  
  print(sensitivity)
  
  fwrite(
    sensitivity,
    "results/queuing/gap_threshold_sensitivity.csv"
  )
  
  # STEP 9: Event duration statistics
  
  duration_stats <- events[
    complete_episode == TRUE &
      mode %in% c("anchor", "berth"),
    .(
      events = .N,
      mean_hours = mean(duration_hours),
      median_hours = median(duration_hours),
      sd_hours = sd(duration_hours),
      p95_hours = as.numeric(
        quantile(duration_hours, 0.95)
      ),
      max_hours = max(duration_hours)
    ),
    by = .(port, mode)
  ]
  
  print(duration_stats)
  
  fwrite(
    duration_stats,
    "results/queuing/event_duration_statistics.csv"
  )
  
  # STEP 10: Visualizations
  
  cat("\nSTEP 8: Generating plots...\n")
  
  p1 <- ggplot(
    events[, .N, by = .(port, mode)],
    aes(x = port, y = N, fill = mode)
  ) +
    geom_col(position = "dodge") +
    coord_flip() +
    theme_minimal() +
    labs(
      title = "Reconstructed Operational Episodes",
      x = "Port",
      y = "Number of Episodes",
      fill = "Operational Mode"
    )
  
  ggsave(
    "plots/queuing/01_operational_episodes.png",
    p1, width = 11, height = 6, dpi = 300
  )
  
  p2 <- ggplot(
    waiting,
    aes(x = port, y = duration_hours, fill = port)
  ) +
    geom_boxplot() +
    scale_y_log10() +
    theme_minimal() +
    theme(legend.position = "none") +
    labs(
      title = "Complete Anchorage Episode Durations",
      x = "Port",
      y = "Observed Hours (log scale)"
    )
  
  ggsave(
    "plots/queuing/02_waiting_duration.png",
    p2, width = 10, height = 6, dpi = 300
  )
  
  p3 <- ggplot(
    service,
    aes(x = port, y = duration_hours, fill = port)
  ) +
    geom_boxplot() +
    scale_y_log10() +
    theme_minimal() +
    theme(legend.position = "none") +
    labs(
      title = "Complete Berth Episode Durations",
      x = "Port",
      y = "Observed Hours (log scale)"
    )
  
  ggsave(
    "plots/queuing/03_service_duration.png",
    p3, width = 10, height = 6, dpi = 300
  )
  
  p4 <- ggplot(
    sensitivity,
    aes(
      x = threshold_minutes,
      y = total_episodes,
      color = port
    )
  ) +
    geom_line(linewidth = 1) +
    geom_point(size = 3) +
    theme_minimal() +
    labs(
      title = "Gap Threshold Sensitivity Analysis",
      x = "Maximum Observation Gap (minutes)",
      y = "Reconstructed Episodes",
      color = "Port"
    )
  
  ggsave(
    "plots/queuing/04_threshold_sensitivity.png",
    p4, width = 10, height = 6, dpi = 300
  )
  
  # STEP 11: Final report
  
  cat("\n====================================\n")
  cat("VESSEL EVENT RECONSTRUCTION REPORT\n")
  cat("====================================\n")
  
  cat("\nTotal episodes:", nrow(events))
  cat("\nComplete anchorage events:", nrow(waiting))
  cat("\nComplete berth events:", nrow(service))
  cat("\nLinked waiting-service events:", nrow(linked))
  
  cat(
    "\nExecution time:",
    round(as.numeric(difftime(
      Sys.time(),
      start_time,
      units = "mins"
    )), 2),
    "minutes\n"
  )
  
  cat("\nResult files:\n")
  print(list.files("results/queuing"))
  
  cat("\nPlot files:\n")
  print(list.files("plots/queuing"))
  
  cat("\n====================================\n")
  cat("VESSEL EVENT RECONSTRUCTION COMPLETED\n")
  cat("====================================\n")
}

run_reconstruction()
