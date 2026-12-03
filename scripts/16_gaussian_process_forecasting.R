
# ============================================================
# PORTSTOCH
# Script 16: Gaussian Process Forecasting
# ============================================================

library(data.table)
library(ggplot2)

set.seed(42)

cat("\nPORTSTOCH - GAUSSIAN PROCESS FORECASTING\n")

# ------------------------------------------------------------
# 1. Configuration
# ------------------------------------------------------------

RESULT_DIR <- "results/gp"
PLOT_DIR <- "plots/gp"
MODEL_DIR <- "models/gp"

for (d in c(RESULT_DIR, PLOT_DIR, MODEL_DIR)) {
  dir.create(d, recursive = TRUE,
             showWarnings = FALSE)
}

KERNELS <- c("RBF", "Matern32", "RBF_Periodic")

TRAIN_END <- as.Date("2019-12-31")
VALID_END <- as.Date("2022-12-31")
TEST_END <- as.Date("2025-12-31")

# ------------------------------------------------------------
# 2. Load monthly dataset
# ------------------------------------------------------------

data <- fread("data/processed/portstoch_monthly.csv")

stopifnot(all(
  c("Port", "Date", "MeanDwellDays") %in% names(data)
))

data[, Date := as.Date(Date)]

data <- data[
  !is.na(Date) &
    !is.na(Port) &
    is.finite(MeanDwellDays) &
    MeanDwellDays >= 0
]

data[, MonthIndex :=
       (as.integer(format(Date, "%Y")) - 2009) * 12 +
       as.integer(format(Date, "%m")) - 1
]

setorder(data, Port, Date)

stopifnot(
  anyDuplicated(data[, .(Port, MonthIndex)]) == 0
)

ports <- unique(data$Port)

cat("\nAvailable ports:\n")
print(ports)

cat("\nDataset summary:\n")

print(data[, .(
  Observations = .N,
  Start = min(Date),
  End = max(Date)
), by = Port])

# ------------------------------------------------------------
# 3. Covariance kernels
# ------------------------------------------------------------

kernel_matrix <- function(x1, x2, theta, kernel) {
  
  pars <- exp(theta)
  
  signal_variance <- pars[1]
  length_scale <- pars[2]
  
  distance <- abs(outer(x1, x2, "-"))
  
  if (kernel == "RBF") {
    
    K <- signal_variance *
      exp(-distance^2 / (2 * length_scale^2))
    
  } else if (kernel == "Matern32") {
    
    z <- sqrt(3) * distance / length_scale
    
    K <- signal_variance *
      (1 + z) * exp(-z)
    
  } else if (kernel == "RBF_Periodic") {
    
    periodic_variance <- pars[4]
    periodic_scale <- pars[5]
    
    K <- signal_variance *
      exp(-distance^2 / (2 * length_scale^2)) +
      periodic_variance *
      exp(
        -2 * sin(pi * distance / 12)^2 /
          periodic_scale^2
      )
    
  } else {
    
    stop("Unknown covariance kernel")
  }
  
  K
}

# ------------------------------------------------------------
# 4. Negative log marginal likelihood
# ------------------------------------------------------------

negative_log_likelihood <- function(
    theta, x, y, kernel) {
  
  noise_variance <- exp(theta[3])
  
  K <- kernel_matrix(x, x, theta, kernel)
  
  diag(K) <- diag(K) +
    noise_variance + 1e-8
  
  R <- tryCatch(
    chol(K),
    error = function(e) NULL
  )
  
  if (is.null(R)) {
    return(1e12)
  }
  
  alpha <- backsolve(
    R,
    forwardsolve(t(R), y)
  )
  
  value <- 0.5 * sum(y * alpha) +
    sum(log(diag(R))) +
    length(y) * log(2 * pi) / 2
  
  if (!is.finite(value)) {
    return(1e12)
  }
  
  value
}

# ------------------------------------------------------------
# 5. Fit Gaussian Process
# ------------------------------------------------------------

fit_gp <- function(x, y, kernel) {
  
  y_mean <- mean(y)
  y_sd <- sd(y)
  
  if (!is.finite(y_sd) || y_sd < 1e-8) {
    y_sd <- 1
  }
  
  y_scaled <- (y - y_mean) / y_sd
  
  initial <- log(c(1, 12, 0.15))
  
  lower <- log(c(1e-5, 0.5, 1e-5))
  upper <- log(c(100, 240, 10))
  
  if (kernel == "RBF_Periodic") {
    
    initial <- c(initial, log(c(0.3, 1)))
    
    lower <- c(lower, log(c(1e-5, 0.1)))
    upper <- c(upper, log(c(100, 10)))
  }
  
  fit <- optim(
    par = initial,
    fn = negative_log_likelihood,
    x = x,
    y = y_scaled,
    kernel = kernel,
    method = "L-BFGS-B",
    lower = lower,
    upper = upper,
    control = list(maxit = 300)
  )
  
  if (fit$convergence != 0) {
    warning("GP optimizer convergence code: ",
            fit$convergence)
  }
  
  list(
    x = x,
    y = y_scaled,
    y_mean = y_mean,
    y_sd = y_sd,
    theta = fit$par,
    kernel = kernel,
    NLL = fit$value,
    Convergence = fit$convergence
  )
}

# ------------------------------------------------------------
# 6. GP posterior prediction
# ------------------------------------------------------------

predict_gp <- function(model, new_x) {
  
  noise <- exp(model$theta[3])
  
  K <- kernel_matrix(
    model$x, model$x,
    model$theta, model$kernel
  )
  
  diag(K) <- diag(K) + noise + 1e-8
  
  K_star <- kernel_matrix(
    model$x, new_x,
    model$theta, model$kernel
  )
  
  K_new <- kernel_matrix(
    new_x, new_x,
    model$theta, model$kernel
  )
  
  R <- chol(K)
  
  alpha <- backsolve(
    R,
    forwardsolve(t(R), model$y)
  )
  
  mean_scaled <- as.numeric(
    crossprod(K_star, alpha)
  )
  
  v <- forwardsolve(t(R), K_star)
  
  variance <- pmax(
    diag(K_new) - colSums(v^2),
    0
  )
  
  # Include observation noise
  # for predictive uncertainty.
  
  predictive_sd <- sqrt(variance + noise) *
    model$y_sd
  
  predicted <- mean_scaled *
    model$y_sd + model$y_mean
  
  data.table(
    Predicted = predicted,
    PredictiveSD = predictive_sd,
    Lower95 = predicted - 1.96 * predictive_sd,
    Upper95 = predicted + 1.96 * predictive_sd
  )
}

# ------------------------------------------------------------
# 7. Rolling one-step forecasting
# ------------------------------------------------------------

rolling_forecast <- function(
    history, evaluation, fitted) {
  
  predictions <- vector(
    "list", nrow(evaluation)
  )
  
  for (i in seq_len(nrow(evaluation))) {
    
    current <- evaluation[i]
    
    # Only observations preceding the target
    # month are available to the model.
    
    stopifnot(
      all(history$MonthIndex < current$MonthIndex)
    )
    
    model <- fitted
    
    model$x <- history$MonthIndex
    
    model$y <- (
      history$MeanDwellDays - fitted$y_mean
    ) / fitted$y_sd
    
    pred <- predict_gp(
      model,
      current$MonthIndex
    )
    
    previous_month <- history[
      MonthIndex == current$MonthIndex - 1,
      MeanDwellDays
    ]
    
    seasonal_month <- history[
      MonthIndex == current$MonthIndex - 12,
      MeanDwellDays
    ]
    
    pred[, `:=`(
      Date = current$Date,
      Actual = current$MeanDwellDays,
      Persistence = if (
        length(previous_month) == 1
      ) previous_month else NA_real_,
      SeasonalNaive = if (
        length(seasonal_month) == 1
      ) seasonal_month else NA_real_
    )]
    
    predictions[[i]] <- pred
    
    # Reveal current observation only
    # after prediction has been generated.
    
    history <- rbind(
      history,
      current,
      fill = TRUE
    )
  }
  
  rbindlist(predictions)
}

# ------------------------------------------------------------
# 8. Evaluation metrics
# ------------------------------------------------------------

calculate_metrics <- function(actual, predicted) {
  
  valid <- is.finite(actual) &
    is.finite(predicted)
  
  actual <- actual[valid]
  predicted <- predicted[valid]
  
  stopifnot(length(actual) > 0)
  
  error <- actual - predicted
  
  positive <- actual > 1e-8
  
  data.table(
    Observations = length(actual),
    MAE = mean(abs(error)),
    RMSE = sqrt(mean(error^2)),
    MAPE = if (any(positive)) {
      100 * mean(
        abs(error[positive] / actual[positive])
      )
    } else NA_real_
  )
}

# ------------------------------------------------------------
# 9. Kernel selection and testing
# ------------------------------------------------------------

selection_results <- list()
test_results <- list()
evaluation_results <- list()
future_results <- list()
parameter_results <- list()

selection_counter <- 1
evaluation_counter <- 1
parameter_counter <- 1

for (p in ports) {
  
  cat("\n====================================\n")
  cat("Processing port:", p, "\n")
  
  port_data <- data[Port == p]
  
  train <- port_data[Date <= TRAIN_END]
  
  validation <- port_data[
    Date > TRAIN_END & Date <= VALID_END
  ]
  
  test <- port_data[
    Date > VALID_END & Date <= TEST_END
  ]
  
  stopifnot(
    nrow(train) > 24,
    nrow(validation) > 0,
    nrow(test) > 0
  )
  
  port_selection <- list()
  
  # Select kernel using validation data only.
  
  for (k in KERNELS) {
    
    cat("Evaluating kernel:", k, "\n")
    
    fitted <- fit_gp(
      train$MonthIndex,
      train$MeanDwellDays,
      k
    )
    
    validation_pred <- rolling_forecast(
      train,
      validation,
      fitted
    )
    
    metrics <- calculate_metrics(
      validation_pred$Actual,
      validation_pred$Predicted
    )
    
    metrics[, `:=`(
      Port = p,
      Kernel = k,
      NLL = fitted$NLL,
      Convergence = fitted$Convergence
    )]
    
    port_selection[[k]] <- metrics
  }
  
  selected <- rbindlist(port_selection)
  
  setorder(selected, RMSE, MAE)
  
  best_kernel <- selected$Kernel[1]
  
  selected[, Selected := Kernel == best_kernel]
  
  selection_results[[selection_counter]] <- selected
  
  selection_counter <- selection_counter + 1
  
  cat("Selected kernel:", best_kernel, "\n")
  
  # Refit using training and validation data.
  # Test data remains unseen.
  
  pretest <- rbind(train, validation)
  
  final_model <- fit_gp(
    pretest$MonthIndex,
    pretest$MeanDwellDays,
    best_kernel
  )
  
  predictions <- rolling_forecast(
    pretest,
    test,
    final_model
  )
  
  predictions[, `:=`(
    Port = p,
    Kernel = best_kernel
  )]
  
  predictions[, Covered :=
                Actual >= Lower95 & Actual <= Upper95
  ]
  
  test_results[[p]] <- predictions
  
  # Compare all models on identical test months.
  
  common <- predictions[
    is.finite(Predicted) &
      is.finite(Persistence) &
      is.finite(SeasonalNaive)
  ]
  
  for (model_name in c(
    "Gaussian Process",
    "Persistence",
    "Seasonal Naive"
  )) {
    
    forecast_values <- switch(
      model_name,
      "Gaussian Process" = common$Predicted,
      "Persistence" = common$Persistence,
      "Seasonal Naive" = common$SeasonalNaive
    )
    
    metrics <- calculate_metrics(
      common$Actual,
      forecast_values
    )
    
    metrics[, `:=`(
      Port = p,
      Model = model_name,
      Kernel = if (
        model_name == "Gaussian Process"
      ) best_kernel else NA_character_,
      Coverage95 = if (
        model_name == "Gaussian Process"
      ) mean(common$Covered) else NA_real_,
      MeanIntervalWidth = if (
        model_name == "Gaussian Process"
      ) mean(common$Upper95 -
               common$Lower95) else NA_real_
    )]
    
    evaluation_results[[evaluation_counter]] <-
      metrics
    
    evaluation_counter <- evaluation_counter + 1
  }
  
  # Save test-stage model for reproducibility.
  
  saveRDS(
    final_model,
    file.path(
      MODEL_DIR,
      paste0(p, "_gp_test.rds")
    )
  )
  
  # Refit all available observations through 2025
  # for the 2026 forecast.
  
  full_history <- port_data[Date <= TEST_END]
  
  future_model <- fit_gp(
    full_history$MonthIndex,
    full_history$MeanDwellDays,
    best_kernel
  )
  
  future_dates <- seq(
    as.Date("2026-01-01"),
    by = "month",
    length.out = 12
  )
  
  future_index <-
    (as.integer(format(future_dates, "%Y")) -
       2009) * 12 +
    as.integer(format(future_dates, "%m")) - 1
  
  future <- predict_gp(
    future_model,
    future_index
  )
  
  future[, `:=`(
    Port = p,
    Date = future_dates,
    Kernel = best_kernel
  )]
  
  future_results[[p]] <- future
  
  saveRDS(
    future_model,
    file.path(
      MODEL_DIR,
      paste0(p, "_gp_future.rds")
    )
  )
  
  pars <- exp(future_model$theta)
  
  parameter_results[[parameter_counter]] <-
    data.table(
      Port = p,
      Kernel = best_kernel,
      SignalVariance = pars[1],
      LengthScaleMonths = pars[2],
      NoiseVariance = pars[3],
      PeriodicVariance = if (
        length(pars) == 5
      ) pars[4] else NA_real_,
      PeriodicScale = if (
        length(pars) == 5
      ) pars[5] else NA_real_,
      Convergence = future_model$Convergence
    )
  
  parameter_counter <- parameter_counter + 1
}

# ------------------------------------------------------------
# 10. Combine outputs
# ------------------------------------------------------------

kernel_selection <- rbindlist(selection_results)

test_predictions <- rbindlist(test_results)

evaluation <- rbindlist(evaluation_results)

future_forecasts <- rbindlist(future_results)

hyperparameters <- rbindlist(parameter_results)

# ------------------------------------------------------------
# 11. Baseline improvement
# ------------------------------------------------------------

gp_metrics <- evaluation[
  Model == "Gaussian Process",
  .(
    Port,
    GP_MAE = MAE,
    GP_RMSE = RMSE
  )
]

baseline_metrics <- evaluation[
  Model != "Gaussian Process"
]

improvement <- merge(
  baseline_metrics,
  gp_metrics,
  by = "Port"
)

improvement[, MAEImprovementPercent :=
              fifelse(
                MAE > 0,
                100 * (MAE - GP_MAE) / MAE,
                NA_real_
              )]

improvement[, RMSEImprovementPercent :=
              fifelse(
                RMSE > 0,
                100 * (RMSE - GP_RMSE) / RMSE,
                NA_real_
              )]

# ------------------------------------------------------------
# 12. Structural validation
# ------------------------------------------------------------

validation_report <- test_predictions[, .(
  TestObservations = .N,
  FinitePredictions = all(is.finite(Predicted)),
  ValidIntervals = all(
    Lower95 <= Predicted &
      Predicted <= Upper95
  ),
  NonNegativeSD = all(PredictiveSD >= 0),
  NegativePredictions = sum(Predicted < 0),
  Coverage95 = mean(Covered)
), by = Port]

validation_report[, AllTestsPassed :=
                    FinitePredictions &
                    ValidIntervals &
                    NonNegativeSD]

stopifnot(
  all(validation_report$AllTestsPassed),
  all(is.finite(future_forecasts$Predicted)),
  all(future_forecasts$Lower95 <=
        future_forecasts$Upper95),
  nrow(future_forecasts) == length(ports) * 12
)

# ------------------------------------------------------------
# 13. Save CSV outputs
# ------------------------------------------------------------

outputs <- list(
  gp_kernel_selection = kernel_selection,
  gp_test_predictions = test_predictions,
  gp_evaluation_metrics = evaluation,
  gp_future_forecasts = future_forecasts,
  gp_hyperparameters = hyperparameters,
  gp_baseline_improvement = improvement,
  gp_validation = validation_report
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
    "Target",
    "Training period",
    "Validation period",
    "Testing period",
    "Test protocol",
    "Kernel selection",
    "Forecast period",
    "Periodic kernel period",
    "Uncertainty",
    "Predictors"
  ),
  Value = c(
    "Monthly MeanDwellDays",
    "2009-2019",
    "2020-2022",
    "2023-2025",
    "Rolling one-step ahead",
    "Validation RMSE",
    "January-December 2026",
    "12 months",
    "Gaussian predictive intervals",
    "Time index only"
  )
)

fwrite(
  assumptions,
  file.path(RESULT_DIR, "gp_assumptions.csv")
)

# ------------------------------------------------------------
# 14. Visualizations
# ------------------------------------------------------------

theme_set(theme_minimal(base_size = 12))

p1 <- ggplot(
  test_predictions,
  aes(x = Date)
) +
  geom_ribbon(
    aes(ymin = Lower95, ymax = Upper95),
    fill = "steelblue",
    alpha = 0.18
  ) +
  geom_line(
    aes(y = Actual, color = "Actual"),
    linewidth = 0.7
  ) +
  geom_line(
    aes(y = Predicted, color = "GP Prediction"),
    linewidth = 0.8
  ) +
  facet_wrap(~Port, scales = "free_y") +
  labs(
    title = "Gaussian Process Test Predictions",
    subtitle = "Rolling one-month-ahead forecasts",
    y = "Mean dwell time (days)",
    x = NULL,
    color = NULL
  )

ggsave(
  file.path(PLOT_DIR, "01_gp_test_predictions.png"),
  p1, width = 13, height = 9, dpi = 300
)

p2 <- ggplot(
  evaluation,
  aes(x = Model, y = RMSE, fill = Model)
) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~Port, scales = "free_y") +
  labs(
    title = "Forecasting Model Comparison",
    x = NULL,
    y = "RMSE (days)"
  ) +
  theme(
    axis.text.x = element_text(
      angle = 25, hjust = 1
    )
  )

ggsave(
  file.path(PLOT_DIR, "02_gp_model_comparison.png"),
  p2, width = 13, height = 8, dpi = 300
)

p3 <- ggplot(
  kernel_selection,
  aes(x = Kernel, y = RMSE, fill = Selected)
) +
  geom_col() +
  facet_wrap(~Port, scales = "free_y") +
  labs(
    title = "Gaussian Process Kernel Selection",
    subtitle = "Validation-period RMSE",
    x = NULL,
    y = "RMSE (days)"
  )

ggsave(
  file.path(PLOT_DIR, "03_gp_kernel_selection.png"),
  p3, width = 12, height = 8, dpi = 300
)

historical_plot <- data[
  Date >= as.Date("2022-01-01") &
    Date <= TEST_END
]

p4 <- ggplot() +
  geom_line(
    data = historical_plot,
    aes(Date, MeanDwellDays),
    color = "grey35"
  ) +
  geom_ribbon(
    data = future_forecasts,
    aes(Date, ymin = Lower95, ymax = Upper95),
    fill = "steelblue",
    alpha = 0.2
  ) +
  geom_line(
    data = future_forecasts,
    aes(Date, Predicted),
    color = "steelblue",
    linewidth = 1
  ) +
  geom_vline(
    xintercept = as.numeric(
      as.Date("2026-01-01")
    ),
    linetype = "dashed"
  ) +
  facet_wrap(~Port, scales = "free_y") +
  labs(
    title = "2026 Port Dwell Time Forecast",
    subtitle = "Gaussian Process with 95% predictive intervals",
    x = NULL,
    y = "Mean dwell time (days)"
  )

ggsave(
  file.path(PLOT_DIR, "04_gp_future_forecast.png"),
  p4, width = 13, height = 9, dpi = 300
)

p5 <- ggplot(
  validation_report,
  aes(x = Port, y = Coverage95 * 100, fill = Port)
) +
  geom_col(show.legend = FALSE) +
  geom_hline(
    yintercept = 95,
    linetype = "dashed",
    color = "red"
  ) +
  coord_flip() +
  labs(
    title = "Predictive Interval Coverage",
    x = NULL,
    y = "Observed coverage (%)"
  )

ggsave(
  file.path(PLOT_DIR, "05_gp_interval_coverage.png"),
  p5, width = 10, height = 6, dpi = 300
)

# ------------------------------------------------------------
# 15. Final report
# ------------------------------------------------------------

cat("\nSELECTED KERNELS\n")
print(kernel_selection[Selected == TRUE])

cat("\nTEST EVALUATION\n")
print(evaluation)

cat("\nBASELINE IMPROVEMENT\n")
print(improvement[, .(
  Port,
  Model,
  MAEImprovementPercent,
  RMSEImprovementPercent
)])

cat("\nVALIDATION RESULTS\n")
print(validation_report)

cat("\nFuture forecast rows:",
    nrow(future_forecasts))

cat("\n====================================\n")
cat("GAUSSIAN PROCESS FORECASTING COMPLETED\n")
cat("====================================\n")
