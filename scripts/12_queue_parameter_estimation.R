
# =====================================================
# Project: PortStoch
# Script: 12_queue_parameter_estimation.R
# Purpose: Estimate empirical queue parameter proxies
# =====================================================

library(data.table)
library(ggplot2)

set.seed(42)

output_dir <- "results/queuing/parameters"
plot_dir <- "plots/queuing/parameters"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  plot_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

cat("\n====================================\n")
cat("PORTSTOCH QUEUE PARAMETER ESTIMATION\n")
cat("====================================\n")

# -----------------------------------------------------
# STEP 1: Load reconstructed episodes
# -----------------------------------------------------

events <- fread(
  "results/queuing/vessel_operational_episodes.csv"
)

service <- fread(
  "results/queuing/berth_service_events.csv"
)

waiting <- fread(
  "results/queuing/anchorage_events.csv"
)

stopifnot(nrow(events) > 0)
stopifnot(nrow(service) > 0)

events[, start_time := as.POSIXct(
  start_time, tz = "UTC"
)]

service[, start_time := as.POSIXct(
  start_time, tz = "UTC"
)]

waiting[, start_time := as.POSIXct(
  start_time, tz = "UTC"
)]

ports <- sort(unique(events$port))

pilot_start <- as.Date("2025-01-01")
pilot_end <- as.Date("2025-02-01")

observation_days <- as.numeric(
  pilot_end - pilot_start
)

primary_threshold <- 1

thresholds <- c(0, 0.5, 1, 2, 4)

cat("\nObservation period:", observation_days, "days")
cat("\nPrimary duration threshold:", primary_threshold)
cat("\nPorts:", length(ports), "\n")

# -----------------------------------------------------
# STEP 2: Estimate observed berth-entry rate
# Include left-observed berth starts, even if their
# eventual service completion is right-censored.
# -----------------------------------------------------

cat("\nSTEP 2: Estimating berth-entry rates...\n")

berth_entries <- events[
  mode == "berth" &
    left_censored == FALSE &
    !is.na(start_time)
]

entry_rates <- berth_entries[, .(
  ObservedBerthEntries = .N,
  UniqueVessels = uniqueN(mmsi)
), by = port]

entry_rates <- merge(
  data.table(port = ports),
  entry_rates,
  by = "port",
  all.x = TRUE
)

# Zero observed entries is not proof of zero demand.

entry_rates[
  is.na(ObservedBerthEntries),
  ObservedBerthEntries := 0L
]

entry_rates[
  is.na(UniqueVessels),
  UniqueVessels := 0L
]

entry_rates[, ObservationDays := observation_days]

entry_rates[, EntryRatePerDay :=
              ObservedBerthEntries / ObservationDays
]

entry_rates[, RateType :=
              "Observed berth-entry proxy"
]

print(entry_rates)

fwrite(
  entry_rates,
  file.path(output_dir, "berth_entry_rates.csv")
)

# -----------------------------------------------------
# STEP 3: Daily berth-entry distribution
# -----------------------------------------------------

cat("\nSTEP 3: Calculating daily event counts...\n")

daily_counts <- berth_entries[
  ,
  .(Entries = .N),
  by = .(
    port,
    Date = as.Date(start_time, tz = "UTC")
  )
]

calendar <- CJ(
  port = ports,
  Date = seq(
    pilot_start,
    pilot_end - 1,
    by = "day"
  )
)

daily_counts <- merge(
  calendar,
  daily_counts,
  by = c("port", "Date"),
  all.x = TRUE
)

daily_counts[
  is.na(Entries),
  Entries := 0L
]

fwrite(
  daily_counts,
  file.path(output_dir, "daily_berth_entries.csv")
)

# -----------------------------------------------------
# STEP 4: Arrival-count dispersion diagnostics
# Poisson counts should have similar mean and variance.
# -----------------------------------------------------

arrival_diagnostics <- daily_counts[, .(
  Days = .N,
  TotalEntries = sum(Entries),
  MeanDailyEntries = mean(Entries),
  VarianceDailyEntries = var(Entries),
  ZeroEntryDays = sum(Entries == 0),
  MaximumDailyEntries = max(Entries)
), by = port]

arrival_diagnostics[, DispersionIndex :=
                      fifelse(
                        MeanDailyEntries > 0,
                        VarianceDailyEntries / MeanDailyEntries,
                        NA_real_
                      )
]

arrival_diagnostics[, DispersionStatistic :=
                      (Days - 1) * DispersionIndex
]

arrival_diagnostics[, DispersionPValue :=
                      pmin(
                        1,
                        2 * pmin(
                          pchisq(
                            DispersionStatistic,
                            df = Days - 1
                          ),
                          pchisq(
                            DispersionStatistic,
                            df = Days - 1,
                            lower.tail = FALSE
                          )
                        )
                      )
]

arrival_diagnostics[, Interpretation :=
                      fcase(
                        is.na(DispersionIndex),
                        "Unavailable",
                        
                        DispersionPValue < 0.05 &
                          DispersionIndex > 1,
                        "Overdispersed",
                        
                        DispersionPValue < 0.05 &
                          DispersionIndex < 1,
                        "Underdispersed",
                        
                        default = "No significant dispersion departure"
                      )
]

print(arrival_diagnostics)

fwrite(
  arrival_diagnostics,
  file.path(output_dir, "arrival_diagnostics.csv")
)

# -----------------------------------------------------
# STEP 5: Service-rate sensitivity analysis
# -----------------------------------------------------

cat("\nSTEP 5: Estimating service rates...\n")

service_sensitivity <- rbindlist(
  lapply(thresholds, function(threshold) {
    
    rbindlist(
      lapply(ports, function(p) {
        
        all_values <- service[
          port == p &
            is.finite(duration_hours) &
            duration_hours > 0,
          duration_hours
        ]
        
        values <- all_values[
          all_values >= threshold
        ]
        
        n <- length(values)
        
        mean_hours <- if (n > 0) {
          mean(values)
        } else {
          NA_real_
        }
        
        sd_hours <- if (n > 1) {
          sd(values)
        } else {
          NA_real_
        }
        
        data.table(
          port = p,
          
          ThresholdHours = threshold,
          
          OriginalEvents = length(all_values),
          
          RetainedEvents = n,
          
          RetentionPercentage =
            if (length(all_values) > 0) {
              100 * n / length(all_values)
            } else {
              NA_real_
            },
          
          MeanServiceHours = mean_hours,
          
          MedianServiceHours =
            if (n > 0) {
              median(values)
            } else {
              NA_real_
            },
          
          SDServiceHours = sd_hours,
          
          ServiceCV = sd_hours / mean_hours,
          
          ServiceRatePerDay =
            24 / mean_hours
        )
      })
    )
  })
)

print(service_sensitivity)

fwrite(
  service_sensitivity,
  file.path(
    output_dir,
    "service_rate_sensitivity.csv"
  )
)

# -----------------------------------------------------
# STEP 6: Primary service estimates
# -----------------------------------------------------

primary_service <- service_sensitivity[
  ThresholdHours == primary_threshold
]

primary_service[, ServiceDistributionNote :=
                  "Conditional on observed duration >= 1 hour"
]

fwrite(
  primary_service,
  file.path(output_dir, "service_rate_estimates.csv")
)

# -----------------------------------------------------
# STEP 7: Anchorage duration estimates
# These are waiting proxies, not confirmed queue waits.
# -----------------------------------------------------

cat("\nSTEP 7: Estimating anchorage durations...\n")

waiting_summary <- waiting[
  duration_hours >= primary_threshold,
  .(
    AnchorageEvents = .N,
    
    MeanAnchorageHours = mean(duration_hours),
    
    MedianAnchorageHours = median(duration_hours),
    
    SDAnchorageHours = sd(duration_hours),
    
    P95AnchorageHours = as.numeric(
      quantile(duration_hours, 0.95)
    )
  ),
  by = port
]

waiting_summary <- merge(
  data.table(port = ports),
  waiting_summary,
  by = "port",
  all.x = TRUE
)

waiting_summary[
  is.na(AnchorageEvents),
  AnchorageEvents := 0L
]

print(waiting_summary)

fwrite(
  waiting_summary,
  file.path(
    output_dir,
    "anchorage_duration_estimates.csv"
  )
)

# -----------------------------------------------------
# STEP 8: Bootstrap uncertainty
# Resample by vessel to preserve within-vessel grouping.
# -----------------------------------------------------

cat("\nSTEP 8: Estimating service-rate uncertainty...\n")

bootstrap_results <- rbindlist(
  lapply(ports, function(p) {
    
    selected <- service[
      port == p &
        duration_hours >= primary_threshold
    ]
    
    vessel_groups <- split(
      selected$duration_hours,
      selected$mmsi
    )
    
    vessel_count <- length(vessel_groups)
    
    if (vessel_count < 5) {
      
      return(data.table(
        port = p,
        Events = nrow(selected),
        Vessels = vessel_count,
        MeanHoursLower95 = NA_real_,
        MeanHoursUpper95 = NA_real_,
        ServiceRateLower95 = NA_real_,
        ServiceRateUpper95 = NA_real_
      ))
    }
    
    bootstrap_means <- replicate(
      1000,
      {
        sampled <- sample.int(
          vessel_count,
          vessel_count,
          replace = TRUE
        )
        
        mean(
          unlist(
            vessel_groups[sampled],
            use.names = FALSE
          )
        )
      }
    )
    
    bootstrap_rates <- 24 / bootstrap_means
    
    data.table(
      port = p,
      Events = nrow(selected),
      Vessels = vessel_count,
      
      MeanHoursLower95 = as.numeric(
        quantile(bootstrap_means, 0.025)
      ),
      
      MeanHoursUpper95 = as.numeric(
        quantile(bootstrap_means, 0.975)
      ),
      
      ServiceRateLower95 = as.numeric(
        quantile(bootstrap_rates, 0.025)
      ),
      
      ServiceRateUpper95 = as.numeric(
        quantile(bootstrap_rates, 0.975)
      )
    )
  })
)

print(bootstrap_results)

fwrite(
  bootstrap_results,
  file.path(
    output_dir,
    "service_rate_bootstrap.csv"
  )
)

# -----------------------------------------------------
# STEP 9: Integrated queue parameter table
# -----------------------------------------------------

cat("\nSTEP 9: Integrating queue parameters...\n")

parameters <- merge(
  entry_rates,
  primary_service,
  by = "port",
  all.x = TRUE
)

parameters <- merge(
  parameters,
  waiting_summary,
  by = "port",
  all.x = TRUE
)

parameters <- merge(
  parameters,
  bootstrap_results,
  by = "port",
  all.x = TRUE
)

parameters[, LambdaProxy :=
             fifelse(
               ObservedBerthEntries > 0,
               EntryRatePerDay,
               NA_real_
             )
]

parameters[, MuProxy := ServiceRatePerDay]

parameters[, OfferedTraffic :=
             LambdaProxy / MuProxy
]

parameters[, MinimumStableServers :=
             floor(OfferedTraffic) + 1
]

parameters[, AnalysisCategory :=
             fcase(
               port == "LA_Long_Beach",
               "Primary case study",
               
               port == "Seattle",
               "Secondary case study",
               
               port == "NY_NJ",
               "Exploratory queue analysis",
               
               port == "Savannah",
               "Service-only exploratory analysis",
               
               port == "Houston",
               "Anchorage-only analysis",
               
               default = "Unclassified"
             )
]

parameters[, ScenarioEligible :=
             is.finite(LambdaProxy) &
             is.finite(MuProxy) &
             RetainedEvents >= 30
]

parameters[, ParameterLimitation :=
             "Entry-rate and berth-duration proxies; capacity unverified"
]

print(parameters[, .(
  port,
  LambdaProxy,
  MuProxy,
  MeanServiceHours,
  OfferedTraffic,
  MinimumStableServers,
  RetainedEvents,
  ScenarioEligible
)])

fwrite(
  parameters,
  file.path(output_dir, "queue_parameters.csv")
)

# -----------------------------------------------------
# STEP 10: Visualizations
# -----------------------------------------------------

cat("\nSTEP 10: Generating parameter plots...\n")

p1 <- ggplot(
  daily_counts,
  aes(
    x = Date,
    y = Entries,
    color = port
  )
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  facet_wrap(~ port, scales = "free_y") +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(
    title = "Daily Observed Berth Entries",
    subtitle = "January 2025 pilot period",
    x = "Date",
    y = "Observed entries"
  )

ggsave(
  file.path(plot_dir, "01_daily_berth_entries.png"),
  p1,
  width = 12,
  height = 7,
  dpi = 300
)

p2 <- ggplot(
  service_sensitivity[
    is.finite(ServiceRatePerDay)
  ],
  aes(
    x = ThresholdHours,
    y = ServiceRatePerDay,
    color = port
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  labs(
    title = "Service Rate Threshold Sensitivity",
    x = "Minimum berth duration (hours)",
    y = "Service-rate proxy (events/day)",
    color = "Port"
  )

ggsave(
  file.path(plot_dir, "02_service_rate_sensitivity.png"),
  p2,
  width = 11,
  height = 6,
  dpi = 300
)

p3 <- ggplot(
  parameters[
    is.finite(MeanServiceHours)
  ],
  aes(
    x = port,
    y = MeanServiceHours,
    fill = port
  )
) +
  geom_col(width = 0.6) +
  geom_errorbar(
    aes(
      ymin = MeanHoursLower95,
      ymax = MeanHoursUpper95
    ),
    width = 0.2,
    na.rm = TRUE
  ) +
  coord_flip() +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(
    title = "Mean Observed Berth Duration",
    subtitle = "Minimum duration: 1 hour",
    x = "Port",
    y = "Hours"
  )

ggsave(
  file.path(plot_dir, "03_service_duration_uncertainty.png"),
  p3,
  width = 10,
  height = 6,
  dpi = 300
)

p4 <- ggplot(
  parameters[
    is.finite(OfferedTraffic)
  ],
  aes(
    x = port,
    y = OfferedTraffic,
    fill = port
  )
) +
  geom_col(width = 0.6) +
  coord_flip() +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(
    title = "Estimated Offered Traffic Scenarios",
    subtitle = "Based on empirical parameter proxies",
    x = "Port",
    y = "Offered traffic (Erlangs)"
  )

ggsave(
  file.path(plot_dir, "04_offered_traffic.png"),
  p4,
  width = 10,
  height = 6,
  dpi = 300
)

# -----------------------------------------------------
# STEP 11: Final report
# -----------------------------------------------------

cat("\n====================================\n")
cat("QUEUE PARAMETER ESTIMATION REPORT\n")
cat("====================================\n")

cat("\nObservation days:", observation_days)

cat(
  "\nObserved berth entries:",
  nrow(berth_entries)
)

cat(
  "\nPrimary service threshold:",
  primary_threshold,
  "hour"
)

cat(
  "\nScenario eligible ports:",
  sum(parameters$ScenarioEligible)
)

cat("\n\nResult files:\n")
print(list.files(output_dir))

cat("\nPlot files:\n")
print(list.files(plot_dir))

cat("\n====================================\n")
cat("QUEUE PARAMETER ESTIMATION COMPLETED\n")
cat("====================================\n")
