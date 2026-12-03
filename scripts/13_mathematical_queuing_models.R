
# =====================================================
# Project: PortStoch
# Script: 13_mathematical_queuing_models.R
# Purpose: M/M/1 and M/M/c mathematical models
# =====================================================

library(data.table)
library(ggplot2)

output_dir <- "results/queuing/mathematical"
plot_dir <- "plots/queuing/mathematical"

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
cat("PORTSTOCH MATHEMATICAL QUEUING MODELS\n")
cat("====================================\n")

# -----------------------------------------------------
# STEP 1: Load estimated queue parameters
# -----------------------------------------------------

parameters <- fread(
  "results/queuing/parameters/queue_parameters.csv"
)

valid <- parameters[
  is.finite(LambdaProxy) &
    is.finite(MuProxy) &
    LambdaProxy > 0 &
    MuProxy > 0
]

stopifnot(nrow(valid) > 0)

valid[, StudyRole := fcase(
  port == "LA_Long_Beach", "Primary",
  port == "Seattle", "Secondary",
  default = "Exploratory"
)]

print(valid[, .(
  port,
  LambdaProxy,
  MuProxy,
  OfferedTraffic,
  MinimumStableServers,
  StudyRole
)])

# -----------------------------------------------------
# STEP 2: M/M/1 mathematical function
# -----------------------------------------------------

mm1 <- function(lambda, mu) {
  
  stopifnot(lambda >= 0, mu > 0)
  
  rho <- lambda / mu
  
  if (rho >= 1) {
    
    return(data.table(
      Servers = 1L,
      Lambda = lambda,
      Mu = mu,
      Utilization = rho,
      Stable = FALSE,
      P0 = NA_real_,
      ProbabilityWaiting = NA_real_,
      Lq = Inf,
      L = Inf,
      WqHours = Inf,
      WHours = Inf
    ))
  }
  
  P0 <- 1 - rho
  Lq <- rho^2 / (1 - rho)
  L <- rho / (1 - rho)
  
  Wq <- lambda / (mu * (mu - lambda))
  W <- 1 / (mu - lambda)
  
  data.table(
    Servers = 1L,
    Lambda = lambda,
    Mu = mu,
    Utilization = rho,
    Stable = TRUE,
    P0 = P0,
    ProbabilityWaiting = rho,
    Lq = Lq,
    L = L,
    WqHours = Wq * 24,
    WHours = W * 24
  )
}

# -----------------------------------------------------
# STEP 3: M/M/c mathematical function
# Numerically stable Erlang-C calculation
# -----------------------------------------------------

mmc <- function(lambda, mu, servers) {
  
  stopifnot(
    lambda >= 0,
    mu > 0,
    servers >= 1,
    servers == floor(servers)
  )
  
  a <- lambda / mu
  rho <- lambda / (servers * mu)
  
  if (rho >= 1) {
    
    return(data.table(
      Servers = servers,
      Lambda = lambda,
      Mu = mu,
      Utilization = rho,
      Stable = FALSE,
      P0 = NA_real_,
      ProbabilityWaiting = NA_real_,
      Lq = Inf,
      L = Inf,
      WqHours = Inf,
      WHours = Inf
    ))
  }
  
  if (lambda == 0) {
    
    return(data.table(
      Servers = servers,
      Lambda = lambda,
      Mu = mu,
      Utilization = 0,
      Stable = TRUE,
      P0 = 1,
      ProbabilityWaiting = 0,
      Lq = 0,
      L = 0,
      WqHours = 0,
      WHours = 24 / mu
    ))
  }
  
  # Erlang-C normalization using log-space
  
  n <- 0:(servers - 1)
  
  log_terms <- n * log(a) -
    lgamma(n + 1)
  
  log_tail <- servers * log(a) -
    lgamma(servers + 1) -
    log1p(-rho)
  
  all_terms <- c(log_terms, log_tail)
  
  maximum <- max(all_terms)
  
  log_denominator <- maximum +
    log(sum(exp(all_terms - maximum)))
  
  P0 <- exp(-log_denominator)
  
  probability_waiting <- exp(
    log_tail - log_denominator
  )
  
  Wq <- probability_waiting /
    (servers * mu - lambda)
  
  Lq <- lambda * Wq
  
  W <- Wq + 1 / mu
  
  L <- lambda * W
  
  data.table(
    Servers = servers,
    Lambda = lambda,
    Mu = mu,
    Utilization = rho,
    Stable = TRUE,
    P0 = P0,
    ProbabilityWaiting = probability_waiting,
    Lq = Lq,
    L = L,
    WqHours = Wq * 24,
    WHours = W * 24
  )
}

# -----------------------------------------------------
# STEP 4: Mathematical correctness tests
# -----------------------------------------------------

cat("\nSTEP 4: Running mathematical tests...\n")

test1 <- mm1(2, 4)
test2 <- mmc(2, 4, 1)

stopifnot(
  abs(test1$WqHours - 6) < 1e-10,
  abs(test1$Lq - 0.5) < 1e-10,
  abs(test1$Utilization - 0.5) < 1e-10,
  abs(test1$WHours - 12) < 1e-10,
  abs(test1$WqHours - test2$WqHours) < 1e-10,
  abs(test1$Lq - test2$Lq) < 1e-10
)

stopifnot(
  !mm1(5, 4)$Stable,
  !mmc(10, 2, 5)$Stable,
  mmc(0, 2, 3)$WqHours == 0
)

test3 <- mmc(4, 2, 3)

stopifnot(
  abs(test3$ProbabilityWaiting - 4/9) < 1e-10,
  abs(test3$WqHours - 16/3) < 1e-10
)

cat("\nAll mathematical tests PASSED.\n")

# -----------------------------------------------------
# STEP 5: M/M/1 results
# -----------------------------------------------------

cat("\nSTEP 5: Evaluating M/M/1 models...\n")

mm1_results <- rbindlist(
  lapply(seq_len(nrow(valid)), function(i) {
    
    result <- mm1(
      valid$LambdaProxy[i],
      valid$MuProxy[i]
    )
    
    result[, port := valid$port[i]]
    result[, StudyRole := valid$StudyRole[i]]
    result[, Model := "M/M/1"]
    
    result
  })
)

print(mm1_results)

fwrite(
  mm1_results,
  file.path(output_dir, "mm1_results.csv")
)

# -----------------------------------------------------
# STEP 6: M/M/c capacity scenarios
# -----------------------------------------------------

cat("\nSTEP 6: Evaluating M/M/c scenarios...\n")

scenarios <- rbindlist(
  lapply(seq_len(nrow(valid)), function(i) {
    
    lambda <- valid$LambdaProxy[i]
    mu <- valid$MuProxy[i]
    
    minimum_servers <- floor(lambda / mu) + 1
    
    maximum_servers <- max(
      minimum_servers + 20,
      ceiling(lambda / (0.5 * mu))
    )
    
    rbindlist(
      lapply(
        seq_len(maximum_servers),
        function(c) {
          
          result <- mmc(lambda, mu, c)
          
          result[, port := valid$port[i]]
          result[, StudyRole := valid$StudyRole[i]]
          result[, Model := "M/M/c"]
          
          result
        }
      )
    )
  })
)

scenarios[, UtilizationPercent :=
            100 * Utilization
]

scenarios[, ProbabilityWaitingPercent :=
            100 * ProbabilityWaiting
]

scenarios[, CapacityType :=
            "Hypothetical equivalent servers"
]

fwrite(
  scenarios,
  file.path(output_dir, "mmc_capacity_scenarios.csv")
)

# -----------------------------------------------------
# STEP 7: Validate Little's Law
# -----------------------------------------------------

cat("\nSTEP 7: Validating Little's Law...\n")

stable <- copy(scenarios[Stable == TRUE])

stable[, LittleLawQueueError :=
         abs(Lq - Lambda * WqHours / 24)
]

stable[, LittleLawSystemError :=
         abs(L - Lambda * WHours / 24)
]

validation <- stable[, .(
  TestedScenarios = .N,
  MaximumQueueError = max(LittleLawQueueError),
  MaximumSystemError = max(LittleLawSystemError),
  AllTestsPassed =
    all(LittleLawQueueError < 1e-8) &
    all(LittleLawSystemError < 1e-8)
), by = port]

stopifnot(all(validation$AllTestsPassed))

print(validation)

fwrite(
  validation,
  file.path(output_dir, "mathematical_validation.csv")
)

# -----------------------------------------------------
# STEP 8: Compare selected capacity levels
# -----------------------------------------------------

cat("\nSTEP 8: Comparing capacity scenarios...\n")

capacity_comparison <- rbindlist(
  lapply(seq_len(nrow(valid)), function(i) {
    
    p <- valid$port[i]
    lambda <- valid$LambdaProxy[i]
    mu <- valid$MuProxy[i]
    
    minimum <- floor(lambda / mu) + 1
    
    targets <- c(
      minimum,
      minimum + 1,
      minimum + 3,
      minimum + 5,
      ceiling(lambda / (0.8 * mu)),
      ceiling(lambda / (0.7 * mu))
    )
    
    labels <- c(
      "Minimum stable",
      "Minimum + 1",
      "Minimum + 3",
      "Minimum + 5",
      "Target utilization 80%",
      "Target utilization 70%"
    )
    
    rbindlist(
      lapply(seq_along(targets), function(j) {
        
        result <- mmc(
          lambda,
          mu,
          targets[j]
        )
        
        result[, port := p]
        result[, Scenario := labels[j]]
        result[, StudyRole := valid$StudyRole[i]]
        
        result
      })
    )
  })
)

print(capacity_comparison)

fwrite(
  capacity_comparison,
  file.path(output_dir, "capacity_comparison.csv")
)

# -----------------------------------------------------
# STEP 9: Service-rate uncertainty scenarios
# -----------------------------------------------------

cat("\nSTEP 9: Testing parameter uncertainty...\n")

uncertainty <- rbindlist(
  lapply(seq_len(nrow(valid)), function(i) {
    
    row <- valid[i]
    
    rates <- c(
      row$ServiceRateLower95,
      row$MuProxy,
      row$ServiceRateUpper95
    )
    
    labels <- c(
      "Lower service rate",
      "Point estimate",
      "Upper service rate"
    )
    
    # Fixed capacity across all uncertainty scenarios
    
    capacity <- ceiling(
      row$LambdaProxy / (0.8 * row$MuProxy)
    )
    
    rbindlist(
      lapply(seq_along(rates), function(j) {
        
        if (!is.finite(rates[j]) ||
            rates[j] <= 0) {
          return(NULL)
        }
        
        result <- mmc(
          row$LambdaProxy,
          rates[j],
          capacity
        )
        
        result[, port := row$port]
        result[, UncertaintyScenario := labels[j]]
        result[, StudyRole := row$StudyRole]
        
        result
      })
    )
  })
)

print(uncertainty)

fwrite(
  uncertainty,
  file.path(output_dir, "parameter_uncertainty.csv")
)

# -----------------------------------------------------
# STEP 10: Demand stress testing
# -----------------------------------------------------

cat("\nSTEP 10: Testing demand scenarios...\n")

stress <- rbindlist(
  lapply(seq_len(nrow(valid)), function(i) {
    
    row <- valid[i]
    
    capacity <- ceiling(
      row$LambdaProxy / (0.8 * row$MuProxy)
    )
    
    multipliers <- c(
      0.8, 1, 1.1, 1.2, 1.3, 1.5
    )
    
    rbindlist(
      lapply(multipliers, function(multiplier) {
        
        result <- mmc(
          row$LambdaProxy * multiplier,
          row$MuProxy,
          capacity
        )
        
        result[, port := row$port]
        
        result[, DemandMultiplier := multiplier]
        
        result[, DemandChangePercent :=
                 100 * (multiplier - 1)
        ]
        
        result[, StudyRole := row$StudyRole]
        
        result
      })
    )
  })
)

fwrite(
  stress,
  file.path(output_dir, "demand_stress_test.csv")
)

# -----------------------------------------------------
# STEP 11: Preliminary capacity requirements
# Not final optimization
# -----------------------------------------------------

cat("\nSTEP 11: Evaluating service targets...\n")

targets <- c(24, 12, 6, 3, 1)

target_results <- rbindlist(
  lapply(unique(valid$port), function(p) {
    
    available <- scenarios[
      port == p &
        Stable == TRUE
    ]
    
    rbindlist(
      lapply(targets, function(target) {
        
        feasible <- available[
          WqHours <= target &
            Utilization <= 0.85
        ]
        
        if (nrow(feasible) == 0) {
          
          return(data.table(
            port = p,
            TargetWaitingHours = target,
            RequiredServers = NA_integer_,
            EstimatedWaitingHours = NA_real_,
            Utilization = NA_real_,
            Feasible = FALSE
          ))
        }
        
        best <- feasible[which.min(Servers)]
        
        data.table(
          port = p,
          TargetWaitingHours = target,
          RequiredServers = best$Servers,
          EstimatedWaitingHours = best$WqHours,
          Utilization = best$Utilization,
          Feasible = TRUE
        )
      })
    )
  })
)

print(target_results)

fwrite(
  target_results,
  file.path(output_dir, "service_target_scenarios.csv")
)

# -----------------------------------------------------
# STEP 12: Model assumptions and limitations
# -----------------------------------------------------

limitations <- data.table(
  Assumption = c(
    "Arrival process",
    "Service distribution",
    "Server capacity",
    "Queue discipline",
    "Stationarity",
    "Observation period",
    "Parameter selection",
    "Model interpretation"
  ),
  
  Description = c(
    "Poisson assumption; observed berth-entry proxy",
    "Exponential assumption; filtered berth durations",
    "Hypothetical equivalent servers, not physical counts",
    "First come first served",
    "Constant arrival and service rates",
    "January 2025 pilot only",
    "Entry and service samples use different filters",
    "Theoretical scenarios, not validated port forecasts"
  )
)

fwrite(
  limitations,
  file.path(output_dir, "model_assumptions.csv")
)

# -----------------------------------------------------
# STEP 13: Visualizations
# -----------------------------------------------------

cat("\nSTEP 13: Generating plots...\n")

p1 <- ggplot(
  stable,
  aes(
    x = Servers,
    y = WqHours,
    color = port
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  scale_y_log10() +
  facet_wrap(~ port, scales = "free_x") +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(
    title = "Capacity vs Expected Waiting Time",
    subtitle = "Stable M/M/c scenarios",
    x = "Hypothetical servers",
    y = "Expected waiting hours (log scale)"
  )

ggsave(
  file.path(plot_dir, "01_capacity_waiting_time.png"),
  p1,
  width = 12,
  height = 7,
  dpi = 300
)

p2 <- ggplot(
  scenarios,
  aes(
    x = Servers,
    y = UtilizationPercent,
    color = port
  )
) +
  geom_line(linewidth = 1) +
  geom_hline(
    yintercept = 100,
    linetype = "dashed",
    color = "red"
  ) +
  geom_hline(
    yintercept = 80,
    linetype = "dotted"
  ) +
  facet_wrap(~ port, scales = "free") +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(
    title = "Server Capacity and Utilization",
    x = "Hypothetical servers",
    y = "Utilization (%)"
  )

ggsave(
  file.path(plot_dir, "02_capacity_utilization.png"),
  p2,
  width = 12,
  height = 7,
  dpi = 300
)

p3 <- ggplot(
  stable,
  aes(
    x = Servers,
    y = ProbabilityWaitingPercent,
    color = port
  )
) +
  geom_line(linewidth = 1) +
  facet_wrap(~ port, scales = "free_x") +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(
    title = "Probability of Waiting",
    x = "Hypothetical servers",
    y = "Probability (%)"
  )

ggsave(
  file.path(plot_dir, "03_waiting_probability.png"),
  p3,
  width = 12,
  height = 7,
  dpi = 300
)

p4 <- ggplot(
  stress[Stable == TRUE],
  aes(
    x = DemandChangePercent,
    y = WqHours,
    color = port
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~ port, scales = "free_y") +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(
    title = "Demand Stress Testing",
    subtitle = "Stable scenarios only; unstable cases in CSV",
    x = "Demand change (%)",
    y = "Expected waiting hours"
  )

ggsave(
  file.path(plot_dir, "04_demand_stress_test.png"),
  p4,
  width = 12,
  height = 7,
  dpi = 300
)

p5 <- ggplot(
  target_results[Feasible == TRUE],
  aes(
    x = TargetWaitingHours,
    y = RequiredServers,
    color = port
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_x_reverse() +
  theme_minimal() +
  labs(
    title = "Capacity Requirements by Service Target",
    subtitle = "Maximum utilization constraint: 85%",
    x = "Target waiting time (hours)",
    y = "Required hypothetical servers"
  )

ggsave(
  file.path(plot_dir, "05_service_targets.png"),
  p5,
  width = 11,
  height = 6,
  dpi = 300
)

# -----------------------------------------------------
# STEP 14: Final report
# -----------------------------------------------------

cat("\n====================================\n")
cat("MATHEMATICAL QUEUING MODEL REPORT\n")
cat("====================================\n")

cat("\nAnalyzed ports:", nrow(valid))

cat(
  "\nStable M/M/1 models:",
  sum(mm1_results$Stable)
)

cat(
  "\nTotal M/M/c scenarios:",
  nrow(scenarios)
)

cat(
  "\nStable M/M/c scenarios:",
  sum(scenarios$Stable)
)

cat(
  "\nUnstable M/M/c scenarios:",
  sum(!scenarios$Stable)
)

cat(
  "\nMathematical validation:",
  ifelse(
    all(validation$AllTestsPassed),
    "PASSED",
    "FAILED"
  )
)

cat("\n\nResult files:\n")
print(list.files(output_dir))

cat("\nPlot files:\n")
print(list.files(plot_dir))

cat("\n====================================\n")
cat("MATHEMATICAL QUEUING MODELS COMPLETED\n")
cat("====================================\n")
