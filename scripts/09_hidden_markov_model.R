
# =====================================================
# Project: PortStoch
# File: 09_hidden_markov_model.R
# Purpose: Port-specific Gaussian Hidden Markov Models
# =====================================================

library(data.table)
library(depmixS4)
library(ggplot2)

set.seed(42)

dir.create("models/hmm",
           recursive = TRUE,
           showWarnings = FALSE)

dir.create("results/hmm",
           recursive = TRUE,
           showWarnings = FALSE)

dir.create("plots/hmm",
           recursive = TRUE,
           showWarnings = FALSE)

# -----------------------------------------------------
# 1. Load validated monthly dataset
# -----------------------------------------------------

monthly <- fread(
  "data/processed/portstoch_monthly.csv"
)

monthly[, Date := as.IDate(Date)]

setorder(monthly, Port, Date)

stopifnot(
  anyDuplicated(monthly[, .(Port, Date)]) == 0
)

stopifnot(
  all(is.finite(monthly$MeanDwellDays))
)

ports <- unique(monthly$Port)

state_names <- c(
  "Low", "Moderate", "High"
)

all_states <- list()
all_transitions <- list()
all_profiles <- list()
all_metrics <- list()
all_selection <- list()

# -----------------------------------------------------
# 2. Identify uninterrupted monthly sequences
# -----------------------------------------------------

get_sequence_lengths <- function(dates) {
  
  month_index <-
    as.integer(format(dates, "%Y")) * 12 +
    as.integer(format(dates, "%m"))
  
  groups <- cumsum(
    c(TRUE, diff(month_index) != 1)
  )
  
  as.integer(table(groups))
}

# -----------------------------------------------------
# 3. Gaussian HMM forward filtering
# -----------------------------------------------------

forward_filter <- function(
    x, dates, means, sds, A, initial,
    previous_prob = NULL,
    previous_date = NULL) {
  
  k <- length(means)
  
  filtered <- matrix(
    NA_real_,
    nrow = length(x),
    ncol = k
  )
  
  predictions <- numeric(length(x))
  log_scores <- numeric(length(x))
  
  prob <- previous_prob
  last_date <- previous_date
  
  month_id <- function(d) {
    as.integer(format(d, "%Y")) * 12 +
      as.integer(format(d, "%m"))
  }
  
  for (i in seq_along(x)) {
    
    if (
      is.null(prob) ||
      is.null(last_date) ||
      month_id(dates[i]) -
      month_id(last_date) != 1
    ) {
      
      prior <- initial
      
    } else {
      
      prior <- as.numeric(prob %*% A)
      
    }
    
    prior <- prior / sum(prior)
    
    predictions[i] <- sum(prior * means)
    
    log_weights <- log(
      pmax(prior, 1e-300)
    ) + dnorm(
      x[i],
      mean = means,
      sd = sds,
      log = TRUE
    )
    
    offset <- max(log_weights)
    
    weights <- exp(log_weights - offset)
    
    log_scores[i] <-
      offset + log(sum(weights))
    
    prob <- weights / sum(weights)
    
    filtered[i, ] <- prob
    
    last_date <- dates[i]
  }
  
  list(
    probabilities = filtered,
    predictions = predictions,
    log_scores = log_scores,
    final_probability = prob,
    final_date = last_date
  )
}

# -----------------------------------------------------
# 4. Train separate models for each port
# -----------------------------------------------------

for (port in ports) {
  
  cat("\n====================================\n")
  cat("Training HMM:", port, "\n")
  cat("====================================\n")
  
  port_data <- copy(
    monthly[Port == port]
  )
  
  train <- port_data[
    Date < as.IDate("2023-01-01")
  ]
  
  test <- port_data[
    Date >= as.IDate("2023-01-01")
  ]
  
  stopifnot(nrow(train) > 30)
  stopifnot(nrow(test) > 0)
  
  # Standardization using training data only
  
  center <- mean(train$MeanDwellDays)
  spread <- sd(train$MeanDwellDays)
  
  stopifnot(spread > 0)
  
  train[, Z :=
          (MeanDwellDays - center) / spread]
  
  test[, Z :=
         (MeanDwellDays - center) / spread]
  
  ntimes <- get_sequence_lengths(
    train$Date
  )
  
  # ---------------------------------------------------
  # 5. Compare two, three and four-state HMMs
  # ---------------------------------------------------
  
  candidates <- list()
  selection <- list()
  
  for (k in 2:4) {
    
    best_fit <- NULL
    best_ll <- -Inf
    
    # Multiple starts reduce local optimum risk
    
    for (attempt in 1:10) {
      
      set.seed(42 + k * 100 + attempt)
      
      fitted <- tryCatch({
        
        model <- depmix(
          response = Z ~ 1,
          data = as.data.frame(train),
          nstates = k,
          family = gaussian(),
          ntimes = ntimes
        )
        
        fit(
          model,
          verbose = FALSE,
          emcontrol = em.control(
            maxit = 1000,
            tol = 1e-8,
            random.start = TRUE
          )
        )
        
      }, error = function(e) NULL)
      
      if (!is.null(fitted)) {
        
        ll <- as.numeric(logLik(fitted))
        
        valid_sd <- all(sapply(
          seq_len(k),
          function(s) {
            
            p <- getpars(
              fitted@response[[s]][[1]]
            )
            
            is.finite(p[2]) &&
              p[2] > 0.001
          }
        ))
        
        if (
          is.finite(ll) &&
          valid_sd &&
          ll > best_ll
        ) {
          
          best_fit <- fitted
          best_ll <- ll
        }
      }
    }
    
    if (!is.null(best_fit)) {
      
      candidates[[as.character(k)]] <-
        best_fit
      
      selection[[as.character(k)]] <-
        data.table(
          Port = port,
          States = k,
          LogLikelihood = best_ll,
          AIC = AIC(best_fit),
          BIC = BIC(best_fit)
        )
    }
  }
  
  selection_table <- rbindlist(selection)
  
  stopifnot(nrow(selection_table) > 0)
  
  selection_table[, BestBIC :=
                    BIC == min(BIC)]
  
  all_selection[[port]] <- selection_table
  
  print(selection_table)
  
  # Keep three states for the proposed framework.
  # BIC comparison is reported independently.
  
  fitted <- candidates[["3"]]
  
  if (is.null(fitted)) {
    
    stop(
      paste(
        "Three-state model failed for",
        port
      )
    )
  }
  
  # ---------------------------------------------------
  # 6. Extract Gaussian emission parameters
  # ---------------------------------------------------
  
  means <- sapply(1:3, function(s) {
    
    getpars(
      fitted@response[[s]][[1]]
    )[1]
    
  })
  
  sds <- sapply(1:3, function(s) {
    
    getpars(
      fitted@response[[s]][[1]]
    )[2]
    
  })
  
  # Extract transition probability matrix
  
  
  # Extract transition probability matrix
  
  A <- do.call(
    rbind,
    lapply(1:3, function(s) {
      
      as.numeric(
        getpars(fitted@transition[[s]])
      )
      
    })
  )
  
  # Extract initial state probabilities
  
  initial <- as.numeric(
    getpars(fitted@prior)
  )
  
  # Validate transition matrix and probabilities
  
  stopifnot(
    identical(dim(A), c(3L, 3L)),
    length(initial) == 3,
    all(is.finite(A)),
    all(is.finite(initial)),
    all(A >= 0),
    all(initial >= 0),
    all(abs(rowSums(A) - 1) < 1e-6),
    abs(sum(initial) - 1) < 1e-6
  )
  
  cat("\nTransition matrix extracted successfully\n")
  
  print(round(A, 4))
  
  cat("\nInitial state probabilities:\n")
  
  print(round(initial, 4))
  
  
  stopifnot(all(is.finite(A)))
  stopifnot(all(A >= 0))
  stopifnot(all(abs(rowSums(A) - 1) < 1e-6))
  stopifnot(abs(sum(initial) - 1) < 1e-6)
  
  # ---------------------------------------------------
  # 7. Order states by expected dwell time
  # ---------------------------------------------------
  
  ordering <- order(means)
  
  means <- means[ordering]
  sds <- sds[ordering]
  
  A <- A[ordering, ordering]
  
  initial <- initial[ordering]
  
  rownames(A) <- state_names
  colnames(A) <- state_names
  
  print(round(A, 4))
  
  transition_table <- as.data.table(
    A,
    keep.rownames = "FromState"
  )
  
  transition_table[, Port := port]
  
  all_transitions[[port]] <-
    transition_table
  
  # ---------------------------------------------------
  # 8. Historical Viterbi decoding
  # ---------------------------------------------------
  
  decoded <- posterior(
    fitted,
    type = "viterbi"
  )
  
  train[, HiddenState :=
          state_names[
            match(decoded$state, ordering)
          ]]
  
  train[, Dataset := "Training"]
  
  # ---------------------------------------------------
  # 9. State profiles
  # ---------------------------------------------------
  
  profiles <- data.table(
    
    Port = port,
    
    State = state_names,
    
    ExpectedDwellDays =
      means * spread + center,
    
    EmissionSD = sds * spread,
    
    PersistenceProbability = diag(A),
    
    ExpectedStateDurationMonths =
      1 / (1 - diag(A))
    
  )
  
  all_profiles[[port]] <- profiles
  
  print(profiles)
  
  # ---------------------------------------------------
  # 10. Training forward filtering
  # ---------------------------------------------------
  
  train_filter <- forward_filter(
    
    x = train$Z,
    
    dates = train$Date,
    
    means = means,
    
    sds = sds,
    
    A = A,
    
    initial = initial
    
  )
  
  # ---------------------------------------------------
  # 11. Out-of-sample one-step prediction
  # ---------------------------------------------------
  
  test_filter <- forward_filter(
    
    x = test$Z,
    
    dates = test$Date,
    
    means = means,
    
    sds = sds,
    
    A = A,
    
    initial = initial,
    
    previous_prob =
      train_filter$final_probability,
    
    previous_date =
      train_filter$final_date
    
  )
  
  test[, PredictedDwellDays :=
         test_filter$predictions *
         spread + center]
  
  test[, HiddenState :=
         state_names[max.col(
           test_filter$probabilities
         )]]
  
  test[, ProbabilityLow :=
         test_filter$probabilities[, 1]]
  
  test[, ProbabilityModerate :=
         test_filter$probabilities[, 2]]
  
  test[, ProbabilityHigh :=
         test_filter$probabilities[, 3]]
  
  test[, Dataset := "Testing"]
  
  # ---------------------------------------------------
  # 12. Baseline: Previous month dwell time
  # ---------------------------------------------------
  
  previous_values <- c(
    tail(train$MeanDwellDays, 1),
    head(test$MeanDwellDays, -1)
  )
  
  previous_dates <- c(
    tail(train$Date, 1),
    head(test$Date, -1)
  )
  
  current_index <-
    as.integer(format(test$Date, "%Y")) * 12 +
    as.integer(format(test$Date, "%m"))
  
  previous_index <-
    as.integer(format(previous_dates, "%Y")) * 12 +
    as.integer(format(previous_dates, "%m"))
  
  previous_values[
    current_index - previous_index != 1
  ] <- NA_real_
  
  test[, BaselinePrediction :=
         previous_values]
  
  # Evaluate both models on identical months
  
  evaluation <- test[
    is.finite(BaselinePrediction)
  ]
  
  stopifnot(nrow(evaluation) > 0)
  
  metrics <- data.table(
    
    Port = port,
    
    TrainingMonths = nrow(train),
    
    TestingMonths = nrow(test),
    
    EvaluatedMonths = nrow(evaluation),
    
    HMM_MAE = mean(abs(
      evaluation$MeanDwellDays -
        evaluation$PredictedDwellDays
    )),
    
    HMM_RMSE = sqrt(mean(
      (evaluation$MeanDwellDays -
         evaluation$PredictedDwellDays)^2
    )),
    
    Baseline_MAE = mean(abs(
      evaluation$MeanDwellDays -
        evaluation$BaselinePrediction
    )),
    
    Baseline_RMSE = sqrt(mean(
      (evaluation$MeanDwellDays -
         evaluation$BaselinePrediction)^2
    )),
    
    TestLogLikelihood = sum(
      test_filter$log_scores - log(spread)
    ),
    
    BestBICStates =
      selection_table[
        which.min(BIC), States
      ]
    
  )
  
  all_metrics[[port]] <- metrics
  
  print(metrics)
  
  # ---------------------------------------------------
  # 13. Save trained model
  # ---------------------------------------------------
  
  saveRDS(
    
    list(
      model = fitted,
      center = center,
      spread = spread,
      means = means,
      sds = sds,
      transition = A,
      initial = initial,
      state_names = state_names,
      last_probability =
        test_filter$final_probability,
      last_date =
        test_filter$final_date
    ),
    
    file.path(
      "models/hmm",
      paste0(port, "_hmm.rds")
    )
    
  )
  
  all_states[[port]] <- rbindlist(
    list(train, test),
    fill = TRUE
  )
}

# -----------------------------------------------------
# 14. Combine and export model results
# -----------------------------------------------------

states <- rbindlist(
  all_states,
  fill = TRUE
)

transitions <- rbindlist(
  all_transitions
)

profiles <- rbindlist(
  all_profiles
)

metrics <- rbindlist(
  all_metrics
)

selection <- rbindlist(
  all_selection
)

fwrite(
  states,
  "results/hmm/hmm_hidden_states.csv"
)

fwrite(
  transitions,
  "results/hmm/hmm_transition_matrices.csv"
)

fwrite(
  profiles,
  "results/hmm/hmm_state_profiles.csv"
)

fwrite(
  metrics,
  "results/hmm/hmm_evaluation_metrics.csv"
)

fwrite(
  selection,
  "results/hmm/hmm_model_selection.csv"
)

fwrite(
  states[Dataset == "Testing"],
  "results/hmm/hmm_test_predictions.csv"
)

# -----------------------------------------------------
# 15. Visualization theme
# -----------------------------------------------------

theme_hmm <- theme_minimal(
  base_size = 13
) +
  theme(
    plot.title = element_text(
      face = "bold",
      colour = "#142B49"
    ),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

state_colors <- c(
  "Low" = "#16A34A",
  "Moderate" = "#D97706",
  "High" = "#DC2626"
)

states[, HiddenState := factor(
  HiddenState,
  levels = state_names
)]

# -----------------------------------------------------
# 16. Hidden congestion states
# -----------------------------------------------------

p1 <- ggplot(
  states,
  aes(
    x = Date,
    y = MeanDwellDays
  )
) +
  geom_line(
    colour = "grey65",
    linewidth = 0.5
  ) +
  geom_point(
    aes(colour = HiddenState),
    size = 1.8
  ) +
  geom_vline(
    xintercept = as.Date("2023-01-01"),
    linetype = "dashed"
  ) +
  facet_wrap(
    ~ Port,
    scales = "free_y"
  ) +
  scale_colour_manual(
    values = state_colors
  ) +
  labs(
    title = "HMM Inferred Port Congestion States",
    subtitle = "Training: Viterbi; testing: filtered states",
    x = "Year",
    y = "Mean Dwell Days",
    colour = "Hidden State"
  ) +
  theme_hmm

ggsave(
  "plots/hmm/01_hidden_states.png",
  p1,
  width = 14,
  height = 9,
  dpi = 300,
  bg = "white"
)

# -----------------------------------------------------
# 17. Transition probability heatmaps
# -----------------------------------------------------

transition_long <- melt(
  transitions,
  id.vars = c("Port", "FromState"),
  variable.name = "ToState",
  value.name = "Probability"
)

transition_long[, FromState := factor(
  FromState,
  levels = rev(state_names)
)]

transition_long[, ToState := factor(
  ToState,
  levels = state_names
)]

p2 <- ggplot(
  transition_long,
  aes(
    x = ToState,
    y = FromState,
    fill = Probability
  )
) +
  geom_tile(colour = "white") +
  geom_text(
    aes(label = sprintf("%.3f", Probability))
  ) +
  facet_wrap(~ Port) +
  scale_fill_gradient(
    low = "#EFF6FF",
    high = "#2563EB",
    limits = c(0, 1)
  ) +
  labs(
    title = "HMM Transition Probability Matrices",
    x = "Next State",
    y = "Current State"
  ) +
  theme_hmm

ggsave(
  "plots/hmm/02_transition_matrices.png",
  p2,
  width = 13,
  height = 8,
  dpi = 300,
  bg = "white"
)

# -----------------------------------------------------
# 18. Actual vs predicted dwell time
# -----------------------------------------------------

p3 <- ggplot(
  states[Dataset == "Testing"],
  aes(x = Date)
) +
  geom_line(
    aes(
      y = MeanDwellDays,
      colour = "Actual"
    ),
    linewidth = 0.9
  ) +
  geom_line(
    aes(
      y = PredictedDwellDays,
      colour = "HMM Prediction"
    ),
    linewidth = 0.9,
    linetype = "dashed"
  ) +
  facet_wrap(
    ~ Port,
    scales = "free_y"
  ) +
  scale_colour_manual(
    values = c(
      "Actual" = "#142B49",
      "HMM Prediction" = "#DC2626"
    )
  ) +
  labs(
    title = "Out-of-Sample HMM Predictions",
    subtitle = "One-month-ahead predictions: 2023–2025",
    x = "Date",
    y = "Mean Dwell Days",
    colour = NULL
  ) +
  theme_hmm

ggsave(
  "plots/hmm/03_actual_vs_predicted.png",
  p3,
  width = 14,
  height = 9,
  dpi = 300,
  bg = "white"
)

# -----------------------------------------------------
# 19. State profiles
# -----------------------------------------------------

profiles[, State := factor(
  State,
  levels = state_names
)]

p4 <- ggplot(
  profiles,
  aes(
    x = State,
    y = ExpectedDwellDays,
    fill = State
  )
) +
  geom_col() +
  facet_wrap(~ Port) +
  scale_fill_manual(
    values = state_colors
  ) +
  labs(
    title = "Estimated Congestion State Profiles",
    x = "Hidden State",
    y = "Expected Dwell Days"
  ) +
  theme_hmm

ggsave(
  "plots/hmm/04_state_profiles.png",
  p4,
  width = 13,
  height = 8,
  dpi = 300,
  bg = "white"
)

# -----------------------------------------------------
# 20. Model evaluation comparison
# -----------------------------------------------------

metric_long <- melt(
  metrics,
  id.vars = "Port",
  measure.vars = c(
    "HMM_RMSE",
    "Baseline_RMSE"
  ),
  variable.name = "Model",
  value.name = "RMSE"
)

p5 <- ggplot(
  metric_long,
  aes(
    x = Port,
    y = RMSE,
    fill = Model
  )
) +
  geom_col(position = "dodge") +
  labs(
    title = "HMM vs Persistence Baseline",
    x = "Port",
    y = "RMSE (Days)"
  ) +
  theme_hmm +
  theme(
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )

ggsave(
  "plots/hmm/05_model_evaluation.png",
  p5,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)

# -----------------------------------------------------
# 21. Final report
# -----------------------------------------------------

cat("\n====================================\n")
cat("PORTSTOCH HMM FINAL REPORT\n")
cat("====================================\n")

print(metrics)
print(profiles)
print(selection)

cat("\nTotal ports modeled:",
    length(ports), "\n")

cat("\nHMM IMPLEMENTATION COMPLETED SUCCESSFULLY\n")
