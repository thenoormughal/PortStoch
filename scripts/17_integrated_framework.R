
# ============================================================
# PORTSTOCH
# Script 17: Integrated Stochastic Framework
# ============================================================

library(data.table)
library(ggplot2)

set.seed(42)

cat("\nPORTSTOCH - INTEGRATED STOCHASTIC FRAMEWORK\n")

# ------------------------------------------------------------
# 1. Configuration
# ------------------------------------------------------------

RESULT_DIR <- "results/integrated"
PLOT_DIR <- "plots/integrated"

dir.create(RESULT_DIR, recursive = TRUE,
           showWarnings = FALSE)

dir.create(PLOT_DIR, recursive = TRUE,
           showWarnings = FALSE)

# ------------------------------------------------------------
# 2. Load model outputs
# ------------------------------------------------------------

monthly <- fread(
  "data/processed/portstoch_monthly.csv"
)

hmm_states <- fread(
  "results/hmm/hmm_hidden_states.csv"
)

hmm_metrics <- fread(
  "results/hmm/hmm_evaluation_metrics.csv"
)

gp_test <- fread(
  "results/gp/gp_test_predictions.csv"
)

gp_future <- fread(
  "results/gp/gp_future_forecasts.csv"
)

gp_metrics <- fread(
  "results/gp/gp_evaluation_metrics.csv"
)

queue_capacity <- fread(
  "results/queuing/optimization/capacity_recommendations.csv"
)

queue_simulation <- fread(
  "results/queuing/optimization/simulation_supported_capacity.csv"
)

queue_stress <- fread(
  "results/queuing/optimization/demand_stress_optimization.csv"
)

# ------------------------------------------------------------
# 3. Standardize column names
# ------------------------------------------------------------

normalize_names <- function(dt) {
  
  setnames(
    dt,
    names(dt),
    tolower(gsub("[^a-zA-Z0-9]", "", names(dt)))
  )
  
  dt
}

monthly <- normalize_names(monthly)
hmm_states <- normalize_names(hmm_states)
hmm_metrics <- normalize_names(hmm_metrics)
gp_test <- normalize_names(gp_test)
gp_future <- normalize_names(gp_future)
gp_metrics <- normalize_names(gp_metrics)
queue_capacity <- normalize_names(queue_capacity)
queue_simulation <- normalize_names(queue_simulation)
queue_stress <- normalize_names(queue_stress)

monthly[, date := as.Date(date)]
hmm_states[, date := as.Date(date)]
gp_test[, date := as.Date(date)]
gp_future[, date := as.Date(date)]

# Find HMM state column safely.

state_candidates <- c(
  "congestionstate",
  "statelabel",
  "statename",
  "hiddenstate",
  "predictedstate",
  "decodedstate",
  "state"
)

state_column <- intersect(
  state_candidates,
  names(hmm_states)
)

if (length(state_column) == 0) {
  
  print(names(hmm_states))
  
  stop("HMM state column could not be identified.")
}

state_column <- state_column[1]

cat("\nHMM state column:", state_column, "\n")

hmm_history <- hmm_states[, .(
  port,
  date,
  HMMState = as.character(get(state_column))
)]

stopifnot(
  anyDuplicated(hmm_history[, .(port, date)]) == 0
)

# ------------------------------------------------------------
# 4. Integrated historical dataset
# ------------------------------------------------------------

historical <- merge(
  monthly,
  hmm_history,
  by = c("port", "date"),
  all.x = TRUE
)

gp_history <- gp_test[, .(
  port,
  date,
  GPPredictedDwell = predicted,
  GPLower95 = lower95,
  GPUpper95 = upper95,
  GPCovered = covered
)]

historical <- merge(
  historical,
  gp_history,
  by = c("port", "date"),
  all.x = TRUE
)

setorder(historical, port, date)

stopifnot(nrow(historical) == nrow(monthly))

# ------------------------------------------------------------
# 5. Historical congestion thresholds
# ------------------------------------------------------------

# Thresholds derived only from data through 2022.
# These are empirical dwell-time risk categories,
# not HMM hidden states.

thresholds <- monthly[
  date <= as.Date("2022-12-31") &
    is.finite(meandwelldays),
  .(
    LowThreshold = as.numeric(
      quantile(meandwelldays, 1/3)
    ),
    HighThreshold = as.numeric(
      quantile(meandwelldays, 2/3)
    ),
    HistoricalMean = mean(meandwelldays),
    ReferenceMonths = .N
  ),
  by = port
]

# ------------------------------------------------------------
# 6. Forecast-based risk assessment
# ------------------------------------------------------------

forecast <- merge(
  gp_future,
  thresholds,
  by = "port"
)

forecast[, ForecastRisk := fcase(
  predicted <= LowThreshold, "Low",
  predicted <= HighThreshold, "Moderate",
  default = "High"
)]

# Probability that future dwell time exceeds
# the historical high-congestion threshold.

forecast[, HighRiskProbability := fifelse(
  predictivesd > 0,
  pnorm(
    HighThreshold,
    mean = predicted,
    sd = predictivesd,
    lower.tail = FALSE
  ),
  as.numeric(predicted > HighThreshold)
)]

forecast[, UncertaintyWidth :=
           upper95 - lower95]

forecast[, RiskAlert := fcase(
  HighRiskProbability >= 0.70, "High Alert",
  HighRiskProbability >= 0.40, "Watch",
  default = "Routine Monitoring"
)]

# ------------------------------------------------------------
# 7. Latest HMM congestion state
# ------------------------------------------------------------

latest_hmm <- hmm_history[
  !is.na(HMMState)
][order(date), .SD[.N], by = port]

setnames(
  latest_hmm,
  c("date", "HMMState"),
  c("LastHMMDate", "LastHMMState")
)

forecast <- merge(
  forecast,
  latest_hmm,
  by = "port",
  all.x = TRUE
)

# ------------------------------------------------------------
# 8. Queue capacity recommendations
# ------------------------------------------------------------

standard_capacity <- queue_capacity[
  target == "Standard",
  .(
    port,
    BaselineServers = baselineservers,
    MathematicalServers = servers,
    ExpectedWaitingHours = waitinghours,
    ExpectedUtilization = utilization,
    WaitingReductionPercent =
      waitingreductionpercent
  )
]

simulation_capacity <- queue_simulation[, .(
  port,
  SimulationServers = servers,
  SimulatedWaitingHours =
    simulatedwaitinghours,
  SimulatedUtilization =
    simulatedutilization,
  SimulationUpperCI = worstciupper
)]

capacity <- merge(
  standard_capacity,
  simulation_capacity,
  by = "port",
  all.x = TRUE
)

forecast <- merge(
  forecast,
  capacity,
  by = "port",
  all.x = TRUE
)

forecast[, QueueModelAvailable :=
           !is.na(MathematicalServers)]

# ------------------------------------------------------------
# 9. Decision support rules
# ------------------------------------------------------------

forecast[, Recommendation := fcase(
  
  !QueueModelAvailable &
    RiskAlert == "High Alert",
  "Investigate congestion and collect queue data",
  
  !QueueModelAvailable &
    RiskAlert == "Watch",
  "Increase monitoring and validate queue parameters",
  
  !QueueModelAvailable,
  "Routine monitoring; queue capacity unavailable",
  
  RiskAlert == "High Alert",
  "Review capacity and evaluate demand stress scenarios",
  
  RiskAlert == "Watch",
  "Monitor demand and prepare contingency capacity",
  
  default =
    "Routine monitoring and standard capacity review"
)]

# Queue recommendations remain independent scenarios.
# Dwell-time forecasts are not converted into
# vessel arrival rates.

forecast[, CapacityBasis :=
           fifelse(
             QueueModelAvailable,
             "January 2025 berth-entry scenario",
             "Insufficient validated queue parameters"
           )]

setorder(forecast, port, date)

# ------------------------------------------------------------
# 10. Port-level executive summary
# ------------------------------------------------------------

port_summary <- forecast[, .(
  ForecastMonths = .N,
  MeanForecastDwell = mean(predicted),
  MinimumForecastDwell = min(predicted),
  MaximumForecastDwell = max(predicted),
  MeanHighRiskProbability =
    mean(HighRiskProbability),
  HighAlertMonths =
    sum(RiskAlert == "High Alert"),
  WatchMonths =
    sum(RiskAlert == "Watch"),
  RoutineMonths =
    sum(RiskAlert == "Routine Monitoring"),
  LastHMMState = first(LastHMMState),
  LastHMMDate = first(LastHMMDate),
  QueueModelAvailable =
    first(QueueModelAvailable),
  MathematicalServers =
    first(MathematicalServers),
  SimulationServers =
    first(SimulationServers),
  ExpectedWaitingHours =
    first(ExpectedWaitingHours),
  WaitingReductionPercent =
    first(WaitingReductionPercent)
), by = port]

# ------------------------------------------------------------
# 11. HMM and GP performance comparison
# ------------------------------------------------------------

hmm_comparison <- hmm_metrics[, .(
  port,
  Model = "Hidden Markov Model",
  MAE = hmmmae,
  RMSE = hmmrmse
)]

gp_comparison <- gp_metrics[, .(
  port,
  Model = model,
  MAE = mae,
  RMSE = rmse
)]

model_comparison <- rbindlist(
  list(hmm_comparison, gp_comparison)
)

# This is a retrospective comparison.
# It must not be interpreted as an independently
# evaluated model-selection strategy.

setorder(model_comparison, port, RMSE)

model_comparison[, RetrospectiveRank :=
                   seq_len(.N), by = port]

best_observed <- model_comparison[
  RetrospectiveRank == 1
]

# ------------------------------------------------------------
# 12. Demand stress contingency plan
# ------------------------------------------------------------

contingency <- queue_stress[
  strategy == "Adaptive Capacity",
  .(
    port,
    DemandMultiplier = demandmultiplier,
    DemandChangePercent =
      100 * (demandmultiplier - 1),
    RequiredServers = servers,
    WaitingHours = waitinghours,
    Utilization = utilization,
    MeetsTarget = meetstarget
  )
]

setorder(contingency, port, DemandMultiplier)

# ------------------------------------------------------------
# 13. Integrated validation
# ------------------------------------------------------------

validation <- forecast[, .(
  ForecastRows = .N,
  ValidForecasts =
    all(is.finite(predicted)),
  ValidIntervals =
    all(lower95 <= predicted &
          predicted <= upper95),
  ValidRiskProbability =
    all(is.finite(HighRiskProbability) &
          HighRiskProbability >= 0 &
          HighRiskProbability <= 1),
  RecommendationsAvailable =
    all(!is.na(Recommendation)),
  UniqueForecastDates =
    anyDuplicated(date) == 0,
  HistoricalHMMAvailable =
    all(!is.na(LastHMMState)),
  QueueScopeValid =
    all(
      QueueModelAvailable ==
        (port %in% c("LA_Long_Beach", "Seattle"))
    )
), by = port]

validation[, AllTestsPassed :=
             ForecastRows == 12 &
             ValidForecasts &
             ValidIntervals &
             ValidRiskProbability &
             RecommendationsAvailable &
             UniqueForecastDates &
             HistoricalHMMAvailable &
             QueueScopeValid]

stopifnot(
  nrow(forecast) == 60,
  nrow(port_summary) == 5,
  all(validation$AllTestsPassed)
)

# ------------------------------------------------------------
# 14. Save integrated results
# ------------------------------------------------------------

outputs <- list(
  integrated_historical_data = historical,
  congestion_risk_thresholds = thresholds,
  integrated_future_forecasts = forecast,
  integrated_port_summary = port_summary,
  integrated_model_comparison = model_comparison,
  retrospective_best_models = best_observed,
  capacity_contingency_plan = contingency,
  integrated_validation = validation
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

# ------------------------------------------------------------
# 15. Document assumptions
# ------------------------------------------------------------

assumptions <- data.table(
  Component = c(
    "HMM",
    "Gaussian Process",
    "Risk thresholds",
    "High alert",
    "Watch alert",
    "Queue capacity",
    "Queue coverage",
    "Integration",
    "Model comparison",
    "Forecast period"
  ),
  Interpretation = c(
    "Historical congestion state detection",
    "Monthly dwell-time forecasting",
    "Historical 33rd and 67th percentiles through 2022",
    "High dwell exceedance probability >= 0.70",
    "High dwell exceedance probability >= 0.40 and < 0.70",
    "Hypothetical effective server scenarios",
    "LA Long Beach and Seattle only",
    "Rule-based decision support",
    "Retrospective test comparison, not prospective selection",
    "2026 forecasts based on observations through 2025"
  )
)

fwrite(
  assumptions,
  file.path(RESULT_DIR, "integration_assumptions.csv")
)

# ------------------------------------------------------------
# 16. Visualizations
# ------------------------------------------------------------

theme_set(theme_minimal(base_size = 12))

p1 <- ggplot(
  forecast,
  aes(
    x = date,
    y = port,
    fill = HighRiskProbability
  )
) +
  geom_tile(color = "white") +
  scale_fill_gradient(
    low = "#D1FAE5",
    high = "#B91C1C",
    limits = c(0, 1)
  ) +
  labs(
    title = "PortStoch Congestion Risk Forecast",
    subtitle = "Probability of exceeding historical high dwell threshold",
    x = NULL,
    y = NULL,
    fill = "Probability"
  )

ggsave(
  file.path(PLOT_DIR, "01_congestion_risk_heatmap.png"),
  p1, width = 13, height = 6, dpi = 300
)

p2 <- ggplot(
  forecast,
  aes(date, predicted)
) +
  geom_ribbon(
    aes(ymin = lower95, ymax = upper95),
    fill = "steelblue",
    alpha = 0.18
  ) +
  geom_line(
    color = "steelblue",
    linewidth = 1
  ) +
  geom_hline(
    aes(yintercept = HighThreshold),
    linetype = "dashed",
    color = "firebrick"
  ) +
  geom_point(
    aes(color = ForecastRisk),
    size = 2
  ) +
  facet_wrap(~port, scales = "free_y") +
  labs(
    title = "Integrated Dwell Time and Risk Forecast",
    x = NULL,
    y = "Dwell time (days)"
  )

ggsave(
  file.path(PLOT_DIR, "02_integrated_forecast.png"),
  p2, width = 13, height = 9, dpi = 300
)

p3 <- ggplot(
  model_comparison,
  aes(
    x = Model,
    y = RMSE,
    fill = Model
  )
) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~port, scales = "free_y") +
  labs(
    title = "Stochastic Forecasting Performance",
    subtitle = "Retrospective test-period comparison",
    x = NULL,
    y = "RMSE (days)"
  ) +
  theme(
    axis.text.x = element_text(
      angle = 30, hjust = 1
    )
  )

ggsave(
  file.path(PLOT_DIR, "03_model_comparison.png"),
  p3, width = 14, height = 9, dpi = 300
)

p4 <- ggplot(
  contingency,
  aes(
    x = DemandChangePercent,
    y = RequiredServers,
    color = port
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  labs(
    title = "Port Capacity Contingency Planning",
    x = "Demand change (%)",
    y = "Required effective servers"
  )

ggsave(
  file.path(PLOT_DIR, "04_capacity_contingency.png"),
  p4, width = 11, height = 6, dpi = 300
)

risk_counts <- forecast[, .N, by = .(
  port, RiskAlert
)]

p5 <- ggplot(
  risk_counts,
  aes(port, N, fill = RiskAlert)
) +
  geom_col() +
  scale_fill_manual(
    values = c(
      "High Alert" = "#B91C1C",
      "Watch" = "#D97706",
      "Routine Monitoring" = "#15803D"
    )
  ) +
  labs(
    title = "Annual Port Risk Assessment",
    x = NULL,
    y = "Forecast months",
    fill = "Risk level"
  ) +
  coord_flip()

ggsave(
  file.path(PLOT_DIR, "05_annual_risk_assessment.png"),
  p5, width = 11, height = 6, dpi = 300
)

# ------------------------------------------------------------
# 17. Final report
# ------------------------------------------------------------

cat("\nINTEGRATED PORT SUMMARY\n")
print(port_summary)

cat("\nRETROSPECTIVE BEST MODELS\n")
print(best_observed)

cat("\nINTEGRATED VALIDATION\n")
print(validation)

cat("\nHistorical records:", nrow(historical))
cat("\nForecast records:", nrow(forecast))
cat("\nPorts covered:", uniqueN(forecast$port))
cat("\nQueue-enabled ports:",
    uniqueN(forecast[QueueModelAvailable == TRUE, port]))

cat("\n====================================\n")
cat("INTEGRATED FRAMEWORK COMPLETED\n")
cat("====================================\n")
