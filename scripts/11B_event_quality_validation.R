
# =====================================================
# Project: PortStoch
# Script: 11B_event_quality_validation.R
# Purpose: Validate reconstructed maritime events
# =====================================================

library(data.table)
library(ggplot2)

dir.create(
  "results/queuing/validation",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "plots/queuing/validation",
  recursive = TRUE,
  showWarnings = FALSE
)

cat("\n====================================\n")
cat("PORTSTOCH EVENT QUALITY VALIDATION\n")
cat("====================================\n")

# -----------------------------------------------------
# STEP 1: Load reconstructed events
# -----------------------------------------------------

events <- fread(
  "results/queuing/vessel_operational_episodes.csv"
)

waiting <- fread(
  "results/queuing/anchorage_events.csv"
)

service <- fread(
  "results/queuing/berth_service_events.csv"
)

linked <- fread(
  "results/queuing/linked_waiting_service_events.csv"
)

stopifnot(nrow(events) > 0)

cat("\nTotal episodes:", nrow(events))
cat("\nAnchorage events:", nrow(waiting))
cat("\nBerth events:", nrow(service))
cat("\nLinked events:", nrow(linked), "\n")

# -----------------------------------------------------
# STEP 2: Validate event durations
# -----------------------------------------------------

cat("\nSTEP 2: Auditing event durations...\n")

duration_audit <- events[
  complete_episode == TRUE &
    mode %in% c("anchor", "berth"),
  .(
    TotalEvents = .N,
    
    Under5Minutes = sum(
      duration_hours < 5 / 60
    ),
    
    Under15Minutes = sum(
      duration_hours < 15 / 60
    ),
    
    Under30Minutes = sum(
      duration_hours < 0.5
    ),
    
    Under1Hour = sum(
      duration_hours < 1
    ),
    
    Under2Hours = sum(
      duration_hours < 2
    ),
    
    Over24Hours = sum(
      duration_hours > 24
    ),
    
    Over7Days = sum(
      duration_hours > 168
    ),
    
    MeanHours = mean(duration_hours),
    
    MedianHours = median(duration_hours),
    
    MinimumHours = min(duration_hours),
    
    MaximumHours = max(duration_hours)
  ),
  by = .(port, mode)
]

print(duration_audit)

fwrite(
  duration_audit,
  "results/queuing/validation/event_duration_audit.csv"
)

# -----------------------------------------------------
# STEP 3: Minimum duration sensitivity
# -----------------------------------------------------

cat("\nSTEP 3: Testing duration thresholds...\n")

thresholds <- c(
  0, 5 / 60, 15 / 60, 0.5, 1, 2, 4
)

duration_sensitivity <- rbindlist(
  lapply(thresholds, function(threshold) {
    
    events[
      complete_episode == TRUE &
        mode %in% c("anchor", "berth"),
      
      {
        retained <- duration_hours[
          duration_hours >= threshold
        ]
        
        .(
          ThresholdHours = threshold,
          
          OriginalEvents = .N,
          
          RetainedEvents = length(retained),
          
          RemovedEvents = .N - length(retained),
          
          RetentionPercentage =
            100 * length(retained) / .N,
          
          MeanDurationHours =
            if (length(retained) > 0)
              mean(retained)
          else NA_real_,
          
          MedianDurationHours =
            if (length(retained) > 0)
              median(retained)
          else NA_real_
        )
      },
      
      by = .(port, mode)
    ]
  })
)

print(duration_sensitivity)

fwrite(
  duration_sensitivity,
  paste0(
    "results/queuing/validation/",
    "duration_threshold_sensitivity.csv"
  )
)

# -----------------------------------------------------
# STEP 4: Audit immediate operational transitions
# -----------------------------------------------------

cat("\nSTEP 4: Analyzing episode transitions...\n")

transition_audit <- events[
  !is.na(next_mode),
  .(
    TransitionCount = .N,
    CompleteEpisodes = sum(
      complete_episode == TRUE
    ),
    MeanDurationHours = mean(duration_hours)
  ),
  by = .(
    port,
    FromMode = mode,
    ToMode = next_mode
  )
]

setorder(
  transition_audit,
  port,
  -TransitionCount
)

print(transition_audit)

fwrite(
  transition_audit,
  paste0(
    "results/queuing/validation/",
    "episode_transition_audit.csv"
  )
)

# -----------------------------------------------------
# STEP 5: Inspect anchorage exit patterns
# -----------------------------------------------------

cat("\nSTEP 5: Auditing anchorage exits...\n")

anchor_exits <- copy(
  events[mode == "anchor"]
)

anchor_exits[
  is.na(next_mode),
  next_mode := "segment_end"
]

anchor_exit_summary <- anchor_exits[
  ,
  .(
    Events = .N,
    CompleteEvents = sum(
      complete_episode == TRUE
    ),
    MeanAnchorHours = mean(duration_hours)
  ),
  by = .(
    port,
    NextMode = next_mode
  )
]

print(anchor_exit_summary)

fwrite(
  anchor_exit_summary,
  paste0(
    "results/queuing/validation/",
    "anchorage_exit_patterns.csv"
  )
)

# -----------------------------------------------------
# STEP 6: Inspect berth entry patterns
# -----------------------------------------------------

cat("\nSTEP 6: Auditing berth entries...\n")

berth_entries <- copy(
  events[mode == "berth"]
)

berth_entries[
  is.na(previous_mode),
  previous_mode := "segment_start"
]

berth_entry_summary <- berth_entries[
  ,
  .(
    Events = .N,
    
    CompleteEvents = sum(
      complete_episode == TRUE
    ),
    
    MeanBerthHours = mean(duration_hours)
  ),
  by = .(
    port,
    PreviousMode = previous_mode
  )
]

print(berth_entry_summary)

fwrite(
  berth_entry_summary,
  paste0(
    "results/queuing/validation/",
    "berth_entry_patterns.csv"
  )
)

# -----------------------------------------------------
# STEP 7: Inspect potential anchor-to-berth paths
# These are diagnostic candidates, not confirmed visits.
# -----------------------------------------------------

cat("\nSTEP 7: Inspecting potential vessel journeys...\n")

events[, start_time := as.POSIXct(
  start_time, tz = "UTC"
)]

events[, last_time := as.POSIXct(
  last_time, tz = "UTC"
)]

setorder(
  events,
  port,
  mmsi,
  segment_id,
  episode_id
)

path_audit <- events[, {
  
  anchor_indices <- which(mode == "anchor")
  berth_indices <- which(mode == "berth")
  
  if (
    length(anchor_indices) == 0 ||
    length(berth_indices) == 0
  ) {
    
    NULL
    
  } else {
    
    rbindlist(
      lapply(anchor_indices, function(i) {
        
        candidates <- berth_indices[
          berth_indices > i
        ]
        
        if (length(candidates) == 0) {
          return(NULL)
        }
        
        j <- candidates[1]
        
        intermediate <- if (j > i + 1) {
          mode[(i + 1):(j - 1)]
        } else {
          character(0)
        }
        
        data.table(
          AnchorStart = start_time[i],
          
          BerthStart = start_time[j],
          
          AnchorHours = duration_hours[i],
          
          BerthHours = duration_hours[j],
          
          AnchorComplete = complete_episode[i],
          
          BerthComplete = complete_episode[j],
          
          TimeToBerthHours = as.numeric(
            difftime(
              start_time[j],
              start_time[i],
              units = "hours"
            )
          ),
          
          IntermediateEpisodes =
            length(intermediate),
          
          ContainsUnknown = any(
            intermediate == "unknown_hoteling"
          ),
          
          ContainsTransit = any(
            intermediate == "transit"
          ),
          
          ContainsConflict = any(
            intermediate == "conflict"
          ),
          
          ContainsRepeatedAnchor = any(
            intermediate == "anchor"
          ),
          
          Path = paste(
            c("anchor", intermediate, "berth"),
            collapse = " -> "
          )
        )
      }),
      fill = TRUE
    )
  }
  
}, by = .(port, mmsi, segment_id)]

fwrite(
  path_audit,
  paste0(
    "results/queuing/validation/",
    "potential_anchor_berth_paths.csv"
  )
)

# -----------------------------------------------------
# STEP 8: Summarize candidate paths
# -----------------------------------------------------

if (nrow(path_audit) > 0) {
  
  path_summary <- path_audit[
    ,
    .(
      CandidatePaths = .N,
      
      BothComplete = sum(
        AnchorComplete & BerthComplete
      ),
      
      WithUnknown = sum(ContainsUnknown),
      
      WithTransit = sum(ContainsTransit),
      
      WithRepeatedAnchor = sum(
        ContainsRepeatedAnchor
      ),
      
      WithConflict = sum(ContainsConflict),
      
      Within24Hours = sum(
        TimeToBerthHours <= 24
      ),
      
      Within72Hours = sum(
        TimeToBerthHours <= 72
      ),
      
      Within168Hours = sum(
        TimeToBerthHours <= 168
      )
    ),
    by = port
  ]
  
} else {
  
  path_summary <- data.table(
    port = character(),
    CandidatePaths = integer()
  )
}

print(path_summary)

fwrite(
  path_summary,
  paste0(
    "results/queuing/validation/",
    "potential_path_summary.csv"
  )
)

# -----------------------------------------------------
# STEP 9: Visualization
# -----------------------------------------------------

cat("\nSTEP 9: Generating validation plots...\n")

p1 <- ggplot(
  duration_sensitivity,
  aes(
    x = ThresholdHours,
    y = RetentionPercentage,
    color = port
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~ mode) +
  theme_minimal() +
  labs(
    title = "Event Duration Threshold Sensitivity",
    x = "Minimum Duration (Hours)",
    y = "Retained Events (%)",
    color = "Port"
  )

ggsave(
  paste0(
    "plots/queuing/validation/",
    "01_duration_sensitivity.png"
  ),
  p1,
  width = 12,
  height = 6,
  dpi = 300
)

p2 <- ggplot(
  anchor_exit_summary,
  aes(
    x = port,
    y = Events,
    fill = NextMode
  )
) +
  geom_col(position = "fill") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Anchorage Exit Mode Distribution",
    x = "Port",
    y = "Proportion",
    fill = "Next Mode"
  )

ggsave(
  paste0(
    "plots/queuing/validation/",
    "02_anchorage_exit_patterns.png"
  ),
  p2,
  width = 11,
  height = 6,
  dpi = 300
)

p3 <- ggplot(
  berth_entry_summary,
  aes(
    x = port,
    y = Events,
    fill = PreviousMode
  )
) +
  geom_col(position = "fill") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Berth Entry Mode Distribution",
    x = "Port",
    y = "Proportion",
    fill = "Previous Mode"
  )

ggsave(
  paste0(
    "plots/queuing/validation/",
    "03_berth_entry_patterns.png"
  ),
  p3,
  width = 11,
  height = 6,
  dpi = 300
)

# -----------------------------------------------------
# STEP 10: Final validation report
# -----------------------------------------------------

cat("\n====================================\n")
cat("EVENT QUALITY VALIDATION REPORT\n")
cat("====================================\n")

cat("\nOriginal episodes:", nrow(events))
cat("\nComplete anchorage events:", nrow(waiting))
cat("\nComplete berth events:", nrow(service))
cat("\nStrict linked events:", nrow(linked))
cat("\nPotential diagnostic paths:", nrow(path_audit))

cat("\n\nGenerated result files:\n")
print(list.files("results/queuing/validation"))

cat("\nGenerated plots:\n")
print(list.files("plots/queuing/validation"))

cat("\n====================================\n")
cat("EVENT QUALITY VALIDATION COMPLETED\n")
cat("====================================\n")
