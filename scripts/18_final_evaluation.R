
# ============================================================
# PORTSTOCH
# Script 18: Final Evaluation and Automated Testing
# ============================================================

library(data.table)
library(ggplot2)

cat("\nPORTSTOCH - FINAL EVALUATION\n")

RESULT_DIR <- "results/final"
PLOT_DIR <- "plots/final"

dir.create(RESULT_DIR, recursive = TRUE,
           showWarnings = FALSE)

dir.create(PLOT_DIR, recursive = TRUE,
           showWarnings = FALSE)

# ------------------------------------------------------------
# 1. Load all final outputs
# ------------------------------------------------------------

monthly <- fread(
  "data/processed/portstoch_monthly.csv"
)

hmm <- fread(
  "results/hmm/hmm_evaluation_metrics.csv"
)

transitions <- fread(
  "results/hmm/hmm_transition_matrices.csv"
)

gp <- fread(
  "results/gp/gp_evaluation_metrics.csv"
)

gp_predictions <- fread(
  "results/gp/gp_test_predictions.csv"
)

gp_validation <- fread(
  "results/gp/gp_validation.csv"
)

queue_math <- fread(
  "results/queuing/mathematical/mathematical_validation.csv"
)

queue_sim <- fread(
  "results/queuing/simulation/simulation_validation.csv"
)

queue_comparison <- fread(
  "results/queuing/simulation/mathematical_comparison.csv"
)

queue_opt <- fread(
  "results/queuing/optimization/optimization_validation.csv"
)

capacity <- fread(
  "results/queuing/optimization/capacity_recommendations.csv"
)

integrated <- fread(
  "results/integrated/integrated_future_forecasts.csv"
)

integrated_validation <- fread(
  "results/integrated/integrated_validation.csv"
)

comparison <- fread(
  "results/integrated/integrated_model_comparison.csv"
)

port_summary <- fread(
  "results/integrated/integrated_port_summary.csv"
)

# ------------------------------------------------------------
# 2. Automated test framework
# ------------------------------------------------------------

tests <- list()

add_test <- function(module, test_name, condition) {
  
  error_message <- ""
  
  passed <- tryCatch(
    isTRUE(condition),
    error = function(e) {
      error_message <<- conditionMessage(e)
      FALSE
    }
  )
  
  tests[[length(tests) + 1]] <<- data.table(
    Module = module,
    Test = test_name,
    Passed = passed,
    Status = if (passed) "PASS" else "FAIL",
    Details = error_message
  )
  
  cat(
    if (passed) "[PASS]" else "[FAIL]",
    module, "-", test_name, "\n"
  )
}

# ------------------------------------------------------------
# 3. Dataset tests
# ------------------------------------------------------------

add_test(
  "Dataset", "Monthly record count",
  nrow(monthly) == 1016
)

add_test(
  "Dataset", "Five ports available",
  uniqueN(monthly$Port) == 5
)

add_test(
  "Dataset", "Unique port-month records",
  anyDuplicated(monthly[, .(Port, Date)]) == 0
)

add_test(
  "Dataset", "Valid dwell time",
  all(is.finite(monthly$MeanDwellDays) &
        monthly$MeanDwellDays >= 0)
)

add_test(
  "Dataset", "Historical date range",
  min(as.Date(monthly$Date)) ==
    as.Date("2009-01-01") &&
    max(as.Date(monthly$Date)) ==
    as.Date("2025-12-01")
)

# ------------------------------------------------------------
# 4. Hidden Markov Model tests
# ------------------------------------------------------------

add_test(
  "HMM", "Five evaluated ports",
  nrow(hmm) == 5 &&
    uniqueN(hmm$Port) == 5
)

add_test(
  "HMM", "Finite MAE",
  all(is.finite(hmm$HMM_MAE))
)

add_test(
  "HMM", "Finite RMSE",
  all(is.finite(hmm$HMM_RMSE))
)

add_test(
  "HMM", "Non-negative forecasting errors",
  all(hmm$HMM_MAE >= 0 &
        hmm$HMM_RMSE >= 0)
)

add_test(
  "HMM", "RMSE greater than or equal to MAE",
  all(hmm$HMM_RMSE >= hmm$HMM_MAE - 1e-8)
)

add_test(
  "HMM", "180 evaluated test months",
  sum(hmm$EvaluatedMonths) == 180
)

# ------------------------------------------------------------
# 5. Gaussian Process tests
# ------------------------------------------------------------

add_test(
  "Gaussian Process", "Five ports evaluated",
  uniqueN(gp$Port) == 5
)

add_test(
  "Gaussian Process", "Three forecasting models",
  uniqueN(gp$Model) == 3
)

add_test(
  "Gaussian Process", "180 test predictions",
  nrow(gp_predictions) == 180
)

add_test(
  "Gaussian Process", "Finite predictions",
  all(is.finite(gp_predictions$Predicted))
)

add_test(
  "Gaussian Process", "Valid prediction intervals",
  all(
    gp_predictions$Lower95 <=
      gp_predictions$Predicted &
      gp_predictions$Predicted <=
      gp_predictions$Upper95
  )
)

add_test(
  "Gaussian Process", "Valid predictive uncertainty",
  all(gp_predictions$PredictiveSD >= 0)
)

add_test(
  "Gaussian Process", "Previous validation passed",
  all(gp_validation$AllTestsPassed)
)

add_test(
  "Gaussian Process", "No negative test forecasts",
  all(gp_predictions$Predicted >= 0)
)

# ------------------------------------------------------------
# 6. Mathematical queuing tests
# ------------------------------------------------------------

add_test(
  "Queuing Mathematics",
  "Mathematical validation records available",
  nrow(queue_math) > 0
)

logical_columns <- names(queue_math)[
  vapply(queue_math, is.logical, logical(1))
]

add_test(
  "Queuing Mathematics",
  "Recorded mathematical validation checks",
  length(logical_columns) > 0 &&
    all(vapply(
      queue_math[, ..logical_columns],
      function(x) all(!is.na(x) & x),
      logical(1)
    ))
)

# ------------------------------------------------------------
# 7. Discrete event simulation tests
# ------------------------------------------------------------

add_test(
  "Simulation", "240 replications",
  sum(queue_sim$TotalReplications) == 240
)

add_test(
  "Simulation", "Non-negative waiting",
  all(queue_sim$NonNegativeWaiting)
)

add_test(
  "Simulation", "Valid utilization",
  all(queue_sim$ValidUtilization)
)

add_test(
  "Simulation", "Valid queue length",
  all(queue_sim$ValidQueueLength)
)

add_test(
  "Simulation", "Valid waiting probability",
  all(queue_sim$ValidProbability)
)

add_test(
  "Simulation", "Stable capacity scenarios",
  all(queue_sim$AllScenariosStable)
)

add_test(
  "Simulation", "All structural tests passed",
  all(queue_sim$AllTestsPassed)
)

# ------------------------------------------------------------
# 8. Capacity optimization tests
# ------------------------------------------------------------

add_test(
  "Optimization", "Six optimized scenarios",
  nrow(queue_opt) == 6
)

add_test(
  "Optimization", "Waiting targets achieved",
  all(queue_opt$WaitingTargetMet)
)

add_test(
  "Optimization", "Utilization targets achieved",
  all(queue_opt$UtilizationTargetMet)
)

add_test(
  "Optimization", "Minimum capacity confirmed",
  all(queue_opt$MinimumCapacityConfirmed)
)

add_test(
  "Optimization", "Stable solutions",
  all(queue_opt$Stable)
)

add_test(
  "Optimization", "All optimization tests passed",
  all(queue_opt$AllTestsPassed)
)

# ------------------------------------------------------------
# 9. Integrated framework tests
# ------------------------------------------------------------

add_test(
  "Integration", "60 forecast records",
  nrow(integrated) == 60
)

add_test(
  "Integration", "Five ports covered",
  uniqueN(integrated$port) == 5
)

add_test(
  "Integration", "Unique forecast dates",
  anyDuplicated(
    integrated[, .(port, date)]
  ) == 0
)

add_test(
  "Integration", "Valid risk probabilities",
  all(
    is.finite(integrated$HighRiskProbability) &
      integrated$HighRiskProbability >= 0 &
      integrated$HighRiskProbability <= 1
  )
)

add_test(
  "Integration", "Recommendations available",
  all(
    !is.na(integrated$Recommendation) &
      nzchar(integrated$Recommendation)
  )
)

add_test(
  "Integration", "Two queue-enabled ports",
  uniqueN(
    integrated[QueueModelAvailable == TRUE, port]
  ) == 2
)

add_test(
  "Integration", "Correct queue scope",
  all(
    integrated$QueueModelAvailable ==
      (integrated$port %in%
         c("LA_Long_Beach", "Seattle"))
  )
)

add_test(
  "Integration", "Unavailable capacities remain missing",
  all(is.na(
    integrated[
      QueueModelAvailable == FALSE,
      MathematicalServers
    ]
  ))
)

add_test(
  "Integration", "All integration tests passed",
  all(integrated_validation$AllTestsPassed)
)

# ------------------------------------------------------------
# 10. Saved model artifact tests
# ------------------------------------------------------------

hmm_files <- list.files(
  "models/hmm",
  pattern = "\\.rds$",
  full.names = TRUE
)

gp_files <- list.files(
  "models/gp",
  pattern = "\\.rds$",
  full.names = TRUE
)

add_test(
  "Model Artifacts", "Five HMM model files",
  length(hmm_files) == 5
)

add_test(
  "Model Artifacts", "Ten GP model files",
  length(gp_files) == 10
)

add_test(
  "Model Artifacts", "Saved models readable",
  all(vapply(
    c(hmm_files, gp_files),
    function(path) {
      tryCatch(
        !is.null(readRDS(path)),
        error = function(e) FALSE
      )
    },
    logical(1)
  ))
)

# ------------------------------------------------------------
# 11. Test summary
# ------------------------------------------------------------

test_results <- rbindlist(tests)

test_summary <- test_results[, .(
  TotalTests = .N,
  PassedTests = sum(Passed),
  FailedTests = sum(!Passed),
  PassRate = 100 * mean(Passed)
), by = Module]

overall_tests <- data.table(
  TotalTests = nrow(test_results),
  PassedTests = sum(test_results$Passed),
  FailedTests = sum(!test_results$Passed),
  PassRate = 100 * mean(test_results$Passed)
)

# ------------------------------------------------------------
# 12. Final forecasting comparison
# ------------------------------------------------------------

model_summary <- comparison[, .(
  Ports = uniqueN(port),
  MeanMAE = mean(MAE),
  MeanRMSE = mean(RMSE),
  BestPortCount = sum(RetrospectiveRank == 1)
), by = Model]

setorder(model_summary, MeanRMSE)

# HMM improvement against persistence

hmm_improvement <- hmm[, .(
  Port,
  Model = "Hidden Markov Model",
  MAEImprovementPercent =
    100 * (Baseline_MAE - HMM_MAE) /
    Baseline_MAE,
  RMSEImprovementPercent =
    100 * (Baseline_RMSE - HMM_RMSE) /
    Baseline_RMSE
)]

# GP improvement against persistence

gp_improvement <- fread(
  "results/gp/gp_baseline_improvement.csv"
)

gp_improvement <- gp_improvement[
  Model == "Persistence",
  .(
    Port,
    Model = "Gaussian Process",
    MAEImprovementPercent,
    RMSEImprovementPercent
  )
]

improvement <- rbindlist(
  list(hmm_improvement, gp_improvement)
)

# ------------------------------------------------------------
# 13. Research performance indicators
# ------------------------------------------------------------

performance <- data.table(
  Indicator = c(
    "Historical monthly records",
    "Ports studied",
    "HMM test observations",
    "GP test observations",
    "GP interval coverage percent",
    "GP ports beating persistence by RMSE",
    "HMM ports beating persistence by RMSE",
    "Simulation replications",
    "Theory inside simulation CI scenarios",
    "Optimization scenarios",
    "Integrated forecast records",
    "Queue-enabled ports",
    "Automated tests",
    "Automated test pass rate percent"
  ),
  Value = c(
    nrow(monthly),
    uniqueN(monthly$Port),
    sum(hmm$EvaluatedMonths),
    nrow(gp_predictions),
    100 * mean(gp_predictions$Covered),
    sum(gp_improvement$RMSEImprovementPercent > 0),
    sum(hmm_improvement$RMSEImprovementPercent > 0),
    sum(queue_sim$TotalReplications),
    sum(queue_comparison$TheoryInsideCI),
    nrow(queue_opt),
    nrow(integrated),
    uniqueN(
      integrated[QueueModelAvailable == TRUE, port]
    ),
    nrow(test_results),
    100 * mean(test_results$Passed)
  )
)

# ------------------------------------------------------------
# 14. Research limitations
# ------------------------------------------------------------

limitations <- data.table(
  Component = c(
    "Dataset",
    "Dataset",
    "HMM",
    "Gaussian Process",
    "Gaussian Process",
    "Queuing Theory",
    "Queuing Theory",
    "Simulation",
    "Optimization",
    "Integration",
    "Evaluation",
    "Forecasting"
  ),
  Limitation = c(
    "Missing months and historical AIS quality differences",
    "Operational mode inconsistencies across ports",
    "Three-state framework not optimal by BIC for every port",
    "Time-only predictors and no external covariates",
    "Persistence outperforms GP in Seattle",
    "Observed berth-entry rate is an arrival-rate proxy",
    "Queue optimization restricted to two selected ports",
    "Poisson arrivals and exponential service assumptions",
    "Effective server counts are hypothetical capacities",
    "Rule-based integration rather than a joint probabilistic model",
    "Retrospective model ranking is not prospective model selection",
    "2026 predictions not validated against observed 2026 outcomes"
  )
)

# ------------------------------------------------------------
# 15. Save final evaluation outputs
# ------------------------------------------------------------

outputs <- list(
  final_test_results = test_results,
  final_test_summary = test_summary,
  overall_test_summary = overall_tests,
  final_model_performance = model_summary,
  final_baseline_improvement = improvement,
  research_performance_indicators = performance,
  research_limitations = limitations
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
# 16. Final visualizations
# ------------------------------------------------------------

theme_set(theme_minimal(base_size = 12))

p1 <- ggplot(
  test_summary,
  aes(
    x = reorder(Module, TotalTests),
    y = PassedTests,
    fill = Module
  )
) +
  geom_col(show.legend = FALSE) +
  geom_text(
    aes(label = paste0(
      PassedTests, "/", TotalTests
    )),
    hjust = -0.15
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.2))
  ) +
  labs(
    title = "PortStoch Automated Test Results",
    x = NULL,
    y = "Passed tests"
  )

ggsave(
  file.path(PLOT_DIR, "01_automated_tests.png"),
  p1, width = 11, height = 7, dpi = 300
)

p2 <- ggplot(
  model_summary,
  aes(
    x = reorder(Model, MeanRMSE),
    y = MeanRMSE,
    fill = Model
  )
) +
  geom_col(show.legend = FALSE) +
  geom_text(
    aes(label = round(MeanRMSE, 4)),
    hjust = -0.1
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.2))
  ) +
  labs(
    title = "Overall Forecasting Performance",
    subtitle = "Mean port-level test RMSE",
    x = NULL,
    y = "RMSE (days)"
  )

ggsave(
  file.path(PLOT_DIR, "02_final_model_comparison.png"),
  p2, width = 11, height = 6, dpi = 300
)

p3 <- ggplot(
  improvement,
  aes(
    x = Port,
    y = RMSEImprovementPercent,
    fill = Model
  )
) +
  geom_col(position = "dodge") +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  coord_flip() +
  labs(
    title = "Stochastic Model Improvement",
    subtitle = "Compared with persistence baseline",
    x = NULL,
    y = "RMSE improvement (%)"
  )

ggsave(
  file.path(PLOT_DIR, "03_baseline_improvement.png"),
  p3, width = 12, height = 7, dpi = 300
)

p4 <- ggplot(
  capacity,
  aes(
    x = Target,
    y = WaitingReductionPercent,
    fill = port
  )
) +
  geom_col(position = "dodge") +
  labs(
    title = "Model-Based Port Waiting Time Reduction",
    x = NULL,
    y = "Waiting time reduction (%)"
  )

ggsave(
  file.path(PLOT_DIR, "04_optimization_performance.png"),
  p4, width = 11, height = 6, dpi = 300
)

p5 <- ggplot(
  port_summary,
  aes(
    x = reorder(port, MeanHighRiskProbability),
    y = MeanHighRiskProbability * 100,
    fill = port
  )
) +
  geom_col(show.legend = FALSE) +
  geom_hline(
    yintercept = 70,
    linetype = "dashed",
    color = "red"
  ) +
  coord_flip() +
  labs(
    title = "Integrated Port Congestion Risk",
    subtitle = "Mean forecast exceedance probability",
    x = NULL,
    y = "Risk probability (%)"
  )

ggsave(
  file.path(PLOT_DIR, "05_final_risk_assessment.png"),
  p5, width = 11, height = 6, dpi = 300
)

# ------------------------------------------------------------
# 17. Reproducibility information
# ------------------------------------------------------------

capture.output(
  sessionInfo(),
  file = file.path(
    RESULT_DIR,
    "r_session_information.txt"
  )
)

# ------------------------------------------------------------
# 18. Final console report
# ------------------------------------------------------------

cat("\nFINAL TEST SUMMARY\n")
print(test_summary)

cat("\nOVERALL TEST RESULTS\n")
print(overall_tests)

cat("\nFINAL MODEL PERFORMANCE\n")
print(model_summary)

cat("\nRESEARCH PERFORMANCE INDICATORS\n")
print(performance)

if (any(!test_results$Passed)) {
  
  cat("\nFAILED TESTS\n")
  print(test_results[Passed == FALSE])
  
  stop("Final evaluation contains failed tests.")
}

cat("\n====================================\n")
cat("ALL FINAL AUTOMATED TESTS PASSED\n")
cat("PORTSTOCH FINAL EVALUATION COMPLETED\n")
cat("====================================\n")
