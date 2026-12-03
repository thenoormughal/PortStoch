
# ============================================================
# PORTSTOCH
# Script 15: Port Capacity Optimization
# ============================================================

library(data.table)
library(ggplot2)

set.seed(42)

RESULT_DIR <- "results/queuing/optimization"
PLOT_DIR <- "plots/queuing/optimization"

dir.create(RESULT_DIR, recursive = TRUE,
           showWarnings = FALSE)

dir.create(PLOT_DIR, recursive = TRUE,
           showWarnings = FALSE)

cat("\nPORTSTOCH - CAPACITY OPTIMIZATION\n")

# ------------------------------------------------------------
# 1. Load estimated parameters
# ------------------------------------------------------------

params <- fread(
  "results/queuing/mathematical/mm1_results.csv"
)

params <- params[
  port %in% c("LA_Long_Beach", "Seattle")
]

simulation <- fread(
  "results/queuing/simulation/simulation_summary.csv"
)

stopifnot(nrow(params) == 2)

MAX_UTILIZATION <- 0.85
MAX_WAITING <- 6
PREFERRED_WAITING <- 3

# ------------------------------------------------------------
# 2. Mathematical queue evaluation
# ------------------------------------------------------------

evaluate_queue <- function(lambda, mu, servers) {
  
  a <- lambda / mu
  rho <- a / servers
  
  if (rho >= 1) {
    
    return(data.table(
      Servers = servers,
      Lambda = lambda,
      Mu = mu,
      Utilization = rho,
      Stable = FALSE,
      ProbabilityWaiting = NA_real_,
      WaitingHours = Inf,
      QueueLength = Inf,
      SystemHours = Inf
    ))
  }
  
  log_terms <- (0:(servers - 1)) *
    log(a) - lgamma(1:servers)
  
  log_tail <- servers * log(a) -
    lgamma(servers + 1) -
    log(1 - rho)
  
  terms <- c(log_terms, log_tail)
  
  maximum <- max(terms)
  
  log_denominator <- maximum +
    log(sum(exp(terms - maximum)))
  
  probability_wait <- exp(
    log_tail - log_denominator
  )
  
  waiting_days <- probability_wait /
    (servers * mu - lambda)
  
  data.table(
    Servers = servers,
    Lambda = lambda,
    Mu = mu,
    Utilization = rho,
    Stable = TRUE,
    ProbabilityWaiting = probability_wait,
    WaitingHours = waiting_days * 24,
    QueueLength = lambda * waiting_days,
    SystemHours = 24 * (
      waiting_days + 1 / mu
    )
  )
}

# ------------------------------------------------------------
# 3. Capacity search
# ------------------------------------------------------------

search_capacity <- function(
    lambda,
    mu,
    waiting_target,
    utilization_target) {
  
  minimum <- floor(lambda / mu) + 1
  
  maximum <- max(
    minimum + 50,
    ceiling(lambda / (0.4 * mu))
  )
  
  candidates <- rbindlist(
    lapply(
      minimum:maximum,
      function(c) {
        evaluate_queue(lambda, mu, c)
      }
    )
  )
  
  candidates[, Feasible :=
               Stable &
               Utilization <= utilization_target &
               WaitingHours <= waiting_target]
  
  feasible <- candidates[Feasible == TRUE]
  
  stopifnot(nrow(feasible) > 0)
  
  setorder(feasible, Servers)
  
  list(
    candidates = candidates,
    optimum = feasible[1]
  )
}

# ------------------------------------------------------------
# 4. Optimize normal demand
# ------------------------------------------------------------

all_candidates <- list()
all_optima <- list()

targets <- data.table(
  Target = c(
    "Standard",
    "Preferred",
    "High Performance"
  ),
  WaitingTarget = c(6, 3, 1),
  UtilizationTarget = c(0.85, 0.80, 0.70)
)

counter <- 1

for (i in seq_len(nrow(params))) {
  
  p <- params[i]
  
  for (j in seq_len(nrow(targets))) {
    
    t <- targets[j]
    
    result <- search_capacity(
      p$Lambda,
      p$Mu,
      t$WaitingTarget,
      t$UtilizationTarget
    )
    
    candidates <- result$candidates
    optimum <- result$optimum
    
    candidates[, `:=`(
      port = p$port,
      Target = t$Target,
      WaitingTarget = t$WaitingTarget,
      UtilizationTarget = t$UtilizationTarget
    )]
    
    optimum[, `:=`(
      port = p$port,
      Target = t$Target,
      WaitingTarget = t$WaitingTarget,
      UtilizationTarget = t$UtilizationTarget
    )]
    
    all_candidates[[counter]] <- candidates
    all_optima[[counter]] <- optimum
    
    counter <- counter + 1
  }
}

capacity_candidates <- rbindlist(all_candidates)
optimal_capacity <- rbindlist(all_optima)

# ------------------------------------------------------------
# 5. Baseline comparison
# ------------------------------------------------------------

baseline <- rbindlist(
  lapply(seq_len(nrow(params)), function(i) {
    
    p <- params[i]
    
    c_min <- floor(p$Lambda / p$Mu) + 1
    
    result <- evaluate_queue(
      p$Lambda, p$Mu, c_min
    )
    
    result[, port := p$port]
    
    result
  })
)

baseline_reference <- baseline[, .(
  port,
  BaselineServers = Servers,
  BaselineWaitingHours = WaitingHours,
  BaselineUtilization = Utilization
)]

recommendations <- merge(
  optimal_capacity,
  baseline_reference,
  by = "port"
)

recommendations[, AdditionalServers :=
                  Servers - BaselineServers]

recommendations[, WaitingReductionPercent :=
                  100 * (
                    BaselineWaitingHours - WaitingHours
                  ) / BaselineWaitingHours]

recommendations[, UtilizationReductionPP :=
                  100 * (
                    BaselineUtilization - Utilization
                  )]

# ------------------------------------------------------------
# 6. Demand stress testing
# ------------------------------------------------------------

demand_multipliers <- c(
  0.80, 1.00, 1.10, 1.20, 1.30, 1.50
)

stress_results <- list()
counter <- 1

for (i in seq_len(nrow(params))) {
  
  p <- params[i]
  
  selected <- optimal_capacity[
    port == p$port &
      Target == "Standard"
  ]
  
  for (multiplier in demand_multipliers) {
    
    new_lambda <- p$Lambda * multiplier
    
    fixed <- evaluate_queue(
      new_lambda,
      p$Mu,
      selected$Servers
    )
    
    adaptive <- search_capacity(
      new_lambda,
      p$Mu,
      MAX_WAITING,
      MAX_UTILIZATION
    )$optimum
    
    fixed[, `:=`(
      port = p$port,
      DemandMultiplier = multiplier,
      Strategy = "Fixed Capacity"
    )]
    
    adaptive[, `:=`(
      port = p$port,
      DemandMultiplier = multiplier,
      Strategy = "Adaptive Capacity"
    )]
    
    stress_results[[counter]] <- fixed
    stress_results[[counter + 1]] <- adaptive
    
    counter <- counter + 2
  }
}

stress <- rbindlist(
  stress_results,
  fill = TRUE
)

stress[, MeetsTarget :=
         Stable &
         Utilization <= MAX_UTILIZATION &
         WaitingHours <= MAX_WAITING]

# ------------------------------------------------------------
# 7. Service-rate uncertainty
# ------------------------------------------------------------

service_multipliers <- c(
  0.70, 0.80, 0.90, 1.00, 1.10, 1.20
)

uncertainty_results <- list()
counter <- 1

for (i in seq_len(nrow(params))) {
  
  p <- params[i]
  
  for (multiplier in service_multipliers) {
    
    result <- search_capacity(
      p$Lambda,
      p$Mu * multiplier,
      MAX_WAITING,
      MAX_UTILIZATION
    )$optimum
    
    result[, `:=`(
      port = p$port,
      ServiceMultiplier = multiplier
    )]
    
    uncertainty_results[[counter]] <- result
    
    counter <- counter + 1
  }
}

service_uncertainty <- rbindlist(
  uncertainty_results
)

# ------------------------------------------------------------
# 8. Simulation-supported recommendations
# ------------------------------------------------------------

# Combine identical capacities using replication weights.
# Seattle has two scenarios with 12 servers.

simulation_capacity <- simulation[, .(
  Replications = sum(Replications),
  SimulatedWaitingHours = weighted.mean(
    MeanWaitingHours, Replications
  ),
  SimulatedUtilization = weighted.mean(
    MeanUtilization, Replications
  ),
  WorstCIUpper = max(WaitingCI95Upper)
), by = .(port, Servers)]

simulation_capacity[, MeetsStandard :=
                      WorstCIUpper <= MAX_WAITING &
                      SimulatedUtilization <= MAX_UTILIZATION]

simulation_supported <- simulation_capacity[
  MeetsStandard == TRUE
]

setorder(
  simulation_supported,
  port,
  Servers
)

simulation_supported <- simulation_supported[
  , .SD[1], by = port
]

# ------------------------------------------------------------
# 9. Optimization validation
# ------------------------------------------------------------

validation <- rbindlist(
  lapply(seq_len(nrow(optimal_capacity)), function(i) {
    
    p <- optimal_capacity[i]
    
    previous <- evaluate_queue(
      p$Lambda,
      p$Mu,
      p$Servers - 1
    )
    
    previous_feasible <-
      previous$Stable &&
      previous$Utilization <= p$UtilizationTarget &&
      previous$WaitingHours <= p$WaitingTarget
    
    data.table(
      port = p$port,
      Target = p$Target,
      Stable = p$Stable,
      WaitingTargetMet =
        p$WaitingHours <= p$WaitingTarget,
      UtilizationTargetMet =
        p$Utilization <= p$UtilizationTarget,
      MinimumCapacityConfirmed =
        !previous_feasible
    )
  })
)

validation[, AllTestsPassed :=
             Stable &
             WaitingTargetMet &
             UtilizationTargetMet &
             MinimumCapacityConfirmed]

stopifnot(all(validation$AllTestsPassed))

# ------------------------------------------------------------
# 10. Save outputs
# ------------------------------------------------------------

outputs <- list(
  capacity_candidates = capacity_candidates,
  optimal_capacity = optimal_capacity,
  capacity_recommendations = recommendations,
  demand_stress_optimization = stress,
  service_rate_uncertainty = service_uncertainty,
  simulation_capacity_evaluation = simulation_capacity,
  simulation_supported_capacity = simulation_supported,
  optimization_validation = validation
)

for (name in names(outputs)) {
  
  fwrite(
    outputs[[name]],
    file.path(
      RESULT_DIR,
      paste0(name, ".csv")
    )
  )
}

assumptions <- data.table(
  Parameter = c(
    "Objective",
    "Standard waiting target",
    "Standard utilization target",
    "Capacity interpretation",
    "Arrival rate",
    "Queue model",
    "Service uncertainty",
    "Simulation support"
  ),
  Value = c(
    "Minimum feasible integer capacity",
    "6 hours",
    "85 percent",
    "Hypothetical effective servers",
    "Observed berth-entry rate proxy",
    "M/M/c Erlang-C",
    "Scenario multipliers, not confidence intervals",
    "Available Script 14 scenarios only"
  )
)

fwrite(
  assumptions,
  file.path(RESULT_DIR, "optimization_assumptions.csv")
)

# ------------------------------------------------------------
# 11. Visualizations
# ------------------------------------------------------------

theme_set(theme_minimal(base_size = 12))

p1 <- ggplot(
  recommendations,
  aes(
    x = Target,
    y = Servers,
    fill = port
  )
) +
  geom_col(position = "dodge") +
  labs(
    title = "Optimal Effective Port Capacity",
    x = "Performance target",
    y = "Minimum feasible servers"
  )

ggsave(
  file.path(PLOT_DIR, "01_optimal_capacity.png"),
  p1, width = 10, height = 6, dpi = 300
)

p2 <- ggplot(
  recommendations,
  aes(
    x = Target,
    y = WaitingReductionPercent,
    fill = port
  )
) +
  geom_col(position = "dodge") +
  labs(
    title = "Expected Waiting Time Reduction",
    x = "Performance target",
    y = "Reduction (%)"
  )

ggsave(
  file.path(PLOT_DIR, "02_waiting_reduction.png"),
  p2, width = 10, height = 6, dpi = 300
)

p3 <- ggplot(
  stress[Strategy == "Adaptive Capacity"],
  aes(
    x = DemandMultiplier * 100,
    y = Servers,
    color = port
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  labs(
    title = "Adaptive Capacity under Demand Stress",
    x = "Demand relative to baseline (%)",
    y = "Required effective servers"
  )

ggsave(
  file.path(PLOT_DIR, "03_adaptive_capacity.png"),
  p3, width = 10, height = 6, dpi = 300
)

p4 <- ggplot(
  stress[Stable == TRUE],
  aes(
    x = DemandMultiplier * 100,
    y = WaitingHours,
    color = Strategy
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_hline(
    yintercept = MAX_WAITING,
    linetype = "dashed"
  ) +
  facet_wrap(~port, scales = "free_y") +
  labs(
    title = "Fixed vs Adaptive Capacity",
    subtitle = "Unstable scenarios excluded",
    x = "Demand relative to baseline (%)",
    y = "Waiting time (hours)"
  )

ggsave(
  file.path(PLOT_DIR, "04_demand_stress.png"),
  p4, width = 11, height = 6, dpi = 300
)

p5 <- ggplot(
  service_uncertainty,
  aes(
    x = ServiceMultiplier * 100,
    y = Servers,
    color = port
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  labs(
    title = "Capacity under Service Rate Uncertainty",
    x = "Service rate relative to baseline (%)",
    y = "Required effective servers"
  )

ggsave(
  file.path(PLOT_DIR, "05_service_uncertainty.png"),
  p5, width = 10, height = 6, dpi = 300
)

# ------------------------------------------------------------
# 12. Final results
# ------------------------------------------------------------

cat("\nOPTIMAL CAPACITY\n")

print(recommendations[, .(
  port,
  Target,
  BaselineServers,
  Servers,
  AdditionalServers,
  WaitingHours,
  Utilization,
  WaitingReductionPercent
)])

cat("\nSIMULATION-SUPPORTED CAPACITY\n")
print(simulation_supported)

cat("\nOPTIMIZATION VALIDATION\n")
print(validation)

cat("\n====================================\n")
cat("CAPACITY OPTIMIZATION COMPLETED\n")
cat("====================================\n")
