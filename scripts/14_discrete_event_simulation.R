
# ============================================================
# PORTSTOCH
# Script 14: Discrete Event Simulation
# ============================================================

library(data.table)
library(simmer)
library(ggplot2)

set.seed(42)

cat("\nPORTSTOCH - DISCRETE EVENT SIMULATION\n")

# ------------------------------------------------------------
# 1. Configuration
# ------------------------------------------------------------

RESULT_DIR <- "results/queuing/simulation"
PLOT_DIR <- "plots/queuing/simulation"

dir.create(RESULT_DIR, recursive = TRUE,
           showWarnings = FALSE)

dir.create(PLOT_DIR, recursive = TRUE,
           showWarnings = FALSE)

REPLICATIONS <- 30
WARMUP_DAYS <- 90
MEASUREMENT_DAYS <- 180
TOTAL_DAYS <- WARMUP_DAYS + MEASUREMENT_DAYS

# All simulation time units are hours.

# ------------------------------------------------------------
# 2. Load mathematical parameters
# ------------------------------------------------------------

params <- fread(
  "results/queuing/mathematical/mm1_results.csv"
)

params <- params[
  is.finite(Lambda) &
    is.finite(Mu) &
    Lambda > 0 &
    Mu > 0
]

params <- params[
  port %in% c("LA_Long_Beach", "Seattle")
]

stopifnot(nrow(params) == 2)

print(params[, .(port, Lambda, Mu)])

# ------------------------------------------------------------
# 3. Erlang-C mathematical reference
# ------------------------------------------------------------

erlang_c <- function(lambda, mu, servers) {
  
  a <- lambda / mu
  rho <- a / servers
  
  if (rho >= 1) {
    return(Inf)
  }
  
  log_terms <- (0:(servers - 1)) * log(a) -
    lgamma(1:servers)
  
  log_tail <- servers * log(a) -
    lgamma(servers + 1) -
    log(1 - rho)
  
  values <- c(log_terms, log_tail)
  maximum <- max(values)
  
  log_denominator <- maximum +
    log(sum(exp(values - maximum)))
  
  p_wait <- exp(log_tail - log_denominator)
  
  24 * p_wait / (servers * mu - lambda)
}

# ------------------------------------------------------------
# 4. Single simulation replication
# ------------------------------------------------------------

simulate_port <- function(
    lambda,
    mu,
    servers,
    replication,
    seed) {
  
  set.seed(seed)
  
  lambda_hour <- lambda / 24
  mu_hour <- mu / 24
  
  horizon <- TOTAL_DAYS * 24
  warmup <- WARMUP_DAYS * 24
  measurement_hours <- MEASUREMENT_DAYS * 24
  
  # Generate Poisson arrivals
  
  n_expected <- lambda_hour * horizon
  
  arrival_times <- cumsum(
    rexp(
      ceiling(n_expected * 1.5 + 1000),
      rate = lambda_hour
    )
  )
  
  while (tail(arrival_times, 1) < horizon) {
    
    extra <- tail(arrival_times, 1) +
      cumsum(rexp(1000, rate = lambda_hour))
    
    arrival_times <- c(arrival_times, extra)
  }
  
  arrival_times <- arrival_times[
    arrival_times < horizon
  ]
  
  service_times <- rexp(
    length(arrival_times),
    rate = mu_hour
  )
  
  arrivals <- data.frame(
    time = arrival_times,
    service = service_times
  )
  
  # Define vessel behaviour
  
  vessel <- trajectory("Vessel Journey") %>%
    seize("berth", 1) %>%
    timeout_from_attribute("service") %>%
    release("berth", 1)
  
  # Create virtual port
  
  env <- simmer("PortStoch") %>%
    add_resource(
      "berth",
      capacity = servers,
      queue_size = Inf
    ) %>%
    add_dataframe(
      "vessel",
      vessel,
      arrivals,
      mon = 2,
      time = "absolute",
      col_time = "time",
      col_attributes = "service"
    )
  
  # Complete all generated vessel journeys
  
  env %>% run()
  
  completed <- as.data.table(
    get_mon_arrivals(env)
  )
  
  stopifnot(
    nrow(completed) == nrow(arrivals),
    all(completed$finished)
  )
  
  completed[, WaitingHours :=
              pmax(0, end_time - start_time - activity_time)]
  
  completed[, SystemHours :=
              end_time - start_time]
  
  # Remove warm-up observations
  
  measured <- completed[
    start_time >= warmup &
      start_time < horizon
  ]
  
  stopifnot(nrow(measured) > 0)
  
  # Time-weighted queue and berth occupancy
  # during the measurement window
  
  resources <- as.data.table(
    get_mon_resources(env)
  )
  
  resources <- resources[resource == "berth"]
  
  resources[, NextTime :=
              shift(time, type = "lead", fill = horizon)]
  
  resources[, IntervalHours :=
              pmax(
                0,
                pmin(NextTime, horizon) -
                  pmax(time, warmup)
              )]
  
  utilization <- sum(
    resources$server * resources$IntervalHours
  ) / (servers * measurement_hours)
  
  average_queue <- sum(
    resources$queue * resources$IntervalHours
  ) / measurement_hours
  
  data.table(
    Replication = replication,
    Servers = servers,
    Lambda = lambda,
    Mu = mu,
    Vessels = nrow(measured),
    MeanWaitingHours = mean(measured$WaitingHours),
    MedianWaitingHours = median(measured$WaitingHours),
    P95WaitingHours = as.numeric(
      quantile(measured$WaitingHours, 0.95)
    ),
    MeanServiceHours = mean(measured$activity_time),
    MeanSystemHours = mean(measured$SystemHours),
    ProbabilityWaiting = mean(
      measured$WaitingHours > 1e-8
    ),
    AverageQueueLength = average_queue,
    Utilization = utilization,
    TheoreticalUtilization = lambda / (servers * mu),
    TheoreticalWaitingHours = erlang_c(
      lambda, mu, servers
    )
  )
}

# ------------------------------------------------------------
# 5. Capacity scenarios
# ------------------------------------------------------------

all_results <- list()
counter <- 1

for (i in seq_len(nrow(params))) {
  
  p <- params[i]
  
  offered_traffic <- p$Lambda / p$Mu
  
  minimum_servers <- floor(offered_traffic) + 1
  
  scenarios <- data.table(
    Scenario = c(
      "Minimum Stable",
      "Additional Capacity",
      "Target 80% Utilization",
      "Target 70% Utilization"
    ),
    Servers = c(
      minimum_servers,
      minimum_servers + 3,
      ceiling(offered_traffic / 0.80),
      ceiling(offered_traffic / 0.70)
    )
  )
  
  for (j in seq_len(nrow(scenarios))) {
    
    cat(
      "\nSimulating:", p$port,
      "|", scenarios$Scenario[j],
      "| Servers:", scenarios$Servers[j], "\n"
    )
    
    for (r in seq_len(REPLICATIONS)) {
      
      result <- simulate_port(
        lambda = p$Lambda,
        mu = p$Mu,
        servers = scenarios$Servers[j],
        replication = r,
        seed = 42 + i * 100000 + j * 1000 + r
      )
      
      result[, port := p$port]
      result[, Scenario := scenarios$Scenario[j]]
      
      all_results[[counter]] <- result
      counter <- counter + 1
      
      if (r %% 10 == 0) {
        cat("Completed replication:", r, "\n")
      }
    }
  }
}

simulation_results <- rbindlist(all_results)

# ------------------------------------------------------------
# 6. Aggregate results and confidence intervals
# ------------------------------------------------------------

simulation_summary <- simulation_results[, {
  
  n <- .N
  avg <- mean(MeanWaitingHours)
  
  margin <- qt(0.975, df = n - 1) *
    sd(MeanWaitingHours) / sqrt(n)
  
  list(
    Replications = n,
    TotalVessels = sum(Vessels),
    MeanWaitingHours = avg,
    WaitingCI95Lower = max(0, avg - margin),
    WaitingCI95Upper = avg + margin,
    MeanP95WaitingHours = mean(P95WaitingHours),
    MeanServiceHours = mean(MeanServiceHours),
    MeanSystemHours = mean(MeanSystemHours),
    MeanQueueLength = mean(AverageQueueLength),
    ProbabilityWaiting = mean(ProbabilityWaiting),
    MeanUtilization = mean(Utilization),
    TheoreticalUtilization = first(
      TheoreticalUtilization
    ),
    TheoreticalWaitingHours = first(
      TheoreticalWaitingHours
    )
  )
  
}, by = .(port, Scenario, Servers)]

# ------------------------------------------------------------
# 7. Mathematical versus simulation comparison
# ------------------------------------------------------------

comparison <- copy(simulation_summary)

comparison[, AbsoluteErrorHours :=
             abs(MeanWaitingHours - TheoreticalWaitingHours)]

comparison[, RelativeErrorPercent :=
             fifelse(
               TheoreticalWaitingHours > 1e-6,
               100 * AbsoluteErrorHours /
                 TheoreticalWaitingHours,
               NA_real_
             )]

comparison[, TheoryInsideCI :=
             TheoreticalWaitingHours >= WaitingCI95Lower &
             TheoreticalWaitingHours <= WaitingCI95Upper]

comparison[, UtilizationError :=
             abs(MeanUtilization - TheoreticalUtilization)]

# ------------------------------------------------------------
# 8. Capacity improvement
# ------------------------------------------------------------

baseline <- simulation_summary[
  Scenario == "Minimum Stable",
  .(
    port,
    BaselineWaitingHours = MeanWaitingHours
  )
]

improvement <- merge(
  simulation_summary,
  baseline,
  by = "port"
)

improvement[, WaitingReductionPercent :=
              100 * (
                BaselineWaitingHours - MeanWaitingHours
              ) / BaselineWaitingHours]

# ------------------------------------------------------------
# 9. Simulation validation
# ------------------------------------------------------------

validation <- simulation_results[, .(
  TotalReplications = .N,
  NonNegativeWaiting = all(MeanWaitingHours >= 0),
  ValidUtilization = all(
    Utilization >= 0 &
      Utilization <= 1 + 1e-8
  ),
  ValidQueueLength = all(AverageQueueLength >= 0),
  ValidProbability = all(
    ProbabilityWaiting >= 0 &
      ProbabilityWaiting <= 1
  ),
  AllScenariosStable = all(
    TheoreticalUtilization < 1
  )
), by = port]

validation[, AllTestsPassed :=
             NonNegativeWaiting &
             ValidUtilization &
             ValidQueueLength &
             ValidProbability &
             AllScenariosStable]

# ------------------------------------------------------------
# 10. Save simulation results
# ------------------------------------------------------------

fwrite(
  simulation_results,
  file.path(RESULT_DIR, "simulation_replications.csv")
)

fwrite(
  simulation_summary,
  file.path(RESULT_DIR, "simulation_summary.csv")
)

fwrite(
  comparison,
  file.path(RESULT_DIR, "mathematical_comparison.csv")
)

fwrite(
  improvement,
  file.path(RESULT_DIR, "capacity_improvement.csv")
)

fwrite(
  validation,
  file.path(RESULT_DIR, "simulation_validation.csv")
)

assumptions <- data.table(
  Parameter = c(
    "Arrival process",
    "Service distribution",
    "Queue discipline",
    "Queue capacity",
    "Replications",
    "Warmup days",
    "Measurement days",
    "Time unit",
    "Capacity interpretation",
    "Arrival rate interpretation",
    "Study ports"
  ),
  Value = c(
    "Poisson",
    "Exponential",
    "FIFO",
    "Unlimited",
    as.character(REPLICATIONS),
    as.character(WARMUP_DAYS),
    as.character(MEASUREMENT_DAYS),
    "Hours",
    "Hypothetical effective servers",
    "Observed berth-entry rate proxy",
    "LA_Long_Beach and Seattle"
  )
)

fwrite(
  assumptions,
  file.path(RESULT_DIR, "simulation_assumptions.csv")
)

# ------------------------------------------------------------
# 11. Generate visualizations
# ------------------------------------------------------------

theme_set(theme_minimal(base_size = 12))

p1 <- ggplot(
  simulation_summary,
  aes(
    x = reorder(Scenario, Servers),
    y = MeanWaitingHours,
    fill = port
  )
) +
  geom_col(show.legend = FALSE) +
  geom_errorbar(
    aes(
      ymin = WaitingCI95Lower,
      ymax = WaitingCI95Upper
    ),
    width = 0.2
  ) +
  facet_wrap(~port, scales = "free_y") +
  labs(
    title = "Simulated Vessel Waiting Time",
    subtitle = "Mean and 95% confidence intervals",
    x = NULL,
    y = "Waiting time (hours)"
  ) +
  theme(
    axis.text.x = element_text(
      angle = 25, hjust = 1
    )
  )

ggsave(
  file.path(PLOT_DIR, "01_simulated_waiting_time.png"),
  p1, width = 12, height = 6, dpi = 300
)

p2 <- ggplot(
  comparison,
  aes(
    x = TheoreticalWaitingHours,
    y = MeanWaitingHours,
    color = port
  )
) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(
      ymin = WaitingCI95Lower,
      ymax = WaitingCI95Upper
    ),
    width = 0
  ) +
  labs(
    title = "Mathematical vs Simulation Results",
    x = "Erlang-C waiting time (hours)",
    y = "Simulated waiting time (hours)"
  )

ggsave(
  file.path(PLOT_DIR, "02_mathematical_vs_simulation.png"),
  p2, width = 9, height = 6, dpi = 300
)

p3 <- ggplot(
  simulation_summary,
  aes(
    x = factor(Servers),
    y = MeanUtilization * 100,
    fill = port
  )
) +
  geom_col(
    position = "dodge",
    show.legend = FALSE
  ) +
  geom_hline(
    yintercept = 80,
    linetype = "dashed"
  ) +
  facet_wrap(~port, scales = "free_x") +
  labs(
    title = "Simulated Berth Utilization",
    x = "Effective servers",
    y = "Utilization (%)"
  )

ggsave(
  file.path(PLOT_DIR, "03_simulated_utilization.png"),
  p3, width = 10, height = 6, dpi = 300
)

p4 <- ggplot(
  improvement,
  aes(
    x = Scenario,
    y = WaitingReductionPercent,
    fill = port
  )
) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~port) +
  coord_flip() +
  labs(
    title = "Waiting Time Reduction",
    x = NULL,
    y = "Reduction from minimum capacity (%)"
  )

ggsave(
  file.path(PLOT_DIR, "04_capacity_improvement.png"),
  p4, width = 12, height = 6, dpi = 300
)

p5 <- ggplot(
  simulation_results,
  aes(
    x = Scenario,
    y = MeanWaitingHours,
    fill = port
  )
) +
  geom_boxplot(show.legend = FALSE) +
  facet_wrap(~port, scales = "free_y") +
  labs(
    title = "Simulation Replication Variability",
    x = NULL,
    y = "Mean waiting time (hours)"
  ) +
  theme(
    axis.text.x = element_text(
      angle = 25, hjust = 1
    )
  )

ggsave(
  file.path(PLOT_DIR, "05_replication_variability.png"),
  p5, width = 12, height = 6, dpi = 300
)

# ------------------------------------------------------------
# 12. Final report
# ------------------------------------------------------------

cat("\nSIMULATION SUMMARY\n")
print(simulation_summary)

cat("\nMATHEMATICAL COMPARISON\n")
print(comparison[, .(
  port,
  Scenario,
  Servers,
  MeanWaitingHours,
  TheoreticalWaitingHours,
  AbsoluteErrorHours,
  TheoryInsideCI
)])

cat("\nVALIDATION RESULTS\n")
print(validation)

cat("\nTotal simulations:", nrow(simulation_results))
cat("\nTotal measured vessel journeys:",
    sum(simulation_results$Vessels))

stopifnot(all(validation$AllTestsPassed))

cat("\n==========================================\n")
cat("DISCRETE EVENT SIMULATION COMPLETED\n")
cat("==========================================\n")
