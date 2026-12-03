
# ============================================================
# PORTSTOCH - Interactive Maritime Analytics Dashboard
# ============================================================

library(shiny)
library(bslib)
library(data.table)
library(ggplot2)
library(plotly)
library(DT)

# ------------------------------------------------------------
# Locate project root
# ------------------------------------------------------------

ROOT <- if (dir.exists("results/integrated")) {
  normalizePath(".")
} else if (dir.exists("../results/integrated")) {
  normalizePath("..")
} else {
  stop("PortStoch project root not found.")
}

load_csv <- function(path) {
  fread(file.path(ROOT, path))
}

# ------------------------------------------------------------
# Load research results
# ------------------------------------------------------------

history <- load_csv(
  "results/integrated/integrated_historical_data.csv"
)

future <- load_csv(
  "results/integrated/integrated_future_forecasts.csv"
)

summary_data <- load_csv(
  "results/integrated/integrated_port_summary.csv"
)

comparison <- load_csv(
  "results/integrated/integrated_model_comparison.csv"
)

gp_test <- load_csv(
  "results/gp/gp_test_predictions.csv"
)

capacity <- load_csv(
  "results/queuing/optimization/capacity_recommendations.csv"
)

simulation <- load_csv(
  "results/queuing/simulation/simulation_summary.csv"
)

queue_parameters <- load_csv(
  "results/queuing/mathematical/mm1_results.csv"
)

tests <- load_csv(
  "results/final/final_test_results.csv"
)

test_summary <- load_csv(
  "results/final/final_test_summary.csv"
)

model_performance <- load_csv(
  "results/final/final_model_performance.csv"
)

limitations <- load_csv(
  "results/final/research_limitations.csv"
)

history[, date := as.Date(date)]
future[, date := as.Date(date)]
gp_test[, Date := as.Date(Date)]

ports <- sort(unique(history$port))

port_labels <- c(
  "Houston" = "Houston",
  "Los Angeles / Long Beach" = "LA_Long_Beach",
  "New York / New Jersey" = "NY_NJ",
  "Savannah" = "Savannah",
  "Seattle" = "Seattle"
)

# ------------------------------------------------------------
# Visual theme
# ------------------------------------------------------------

dashboard_theme <- bs_theme(
  version = 5,
  bootswatch = "darkly",
  bg = "#0B1425",
  fg = "#E2E8F0",
  primary = "#38BDF8",
  success = "#22C55E",
  warning = "#F59E0B",
  danger = "#EF4444"
)

plot_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(
      fill = "#111D30", colour = NA
    ),
    panel.background = element_rect(
      fill = "#111D30", colour = NA
    ),
    text = element_text(colour = "#E2E8F0"),
    axis.text = element_text(colour = "#CBD5E1"),
    panel.grid.major = element_line(
      colour = "#29374B"
    ),
    panel.grid.minor = element_blank(),
    legend.background = element_rect(
      fill = "#111D30", colour = NA
    ),
    legend.key = element_rect(
      fill = "#111D30", colour = NA
    )
  )

make_plot <- function(p) {
  ggplotly(p + plot_theme) |>
    layout(
      paper_bgcolor = "#111D30",
      plot_bgcolor = "#111D30",
      font = list(color = "#E2E8F0")
    ) |>
    config(displaylogo = FALSE)
}

make_table <- function(dt) {
  datatable(
    dt,
    rownames = FALSE,
    filter = "top",
    options = list(
      pageLength = 10,
      scrollX = TRUE
    )
  )
}

# ------------------------------------------------------------
# Live Erlang-C capacity calculator
# ------------------------------------------------------------

calculate_queue <- function(lambda, mu, servers) {
  
  a <- lambda / mu
  rho <- a / servers
  
  if (rho >= 1) {
    return(list(
      Stable = FALSE,
      Utilization = rho,
      WaitingHours = Inf,
      QueueLength = Inf,
      ProbabilityWaiting = NA_real_
    ))
  }
  
  if (lambda == 0) {
    return(list(
      Stable = TRUE,
      Utilization = 0,
      WaitingHours = 0,
      QueueLength = 0,
      ProbabilityWaiting = 0
    ))
  }
  
  n <- 0:(servers - 1)
  
  log_terms <- n * log(a) - lgamma(n + 1)
  
  log_tail <- servers * log(a) -
    lgamma(servers + 1) - log1p(-rho)
  
  terms <- c(log_terms, log_tail)
  
  maximum <- max(terms)
  
  log_denominator <- maximum +
    log(sum(exp(terms - maximum)))
  
  probability <- exp(
    log_tail - log_denominator
  )
  
  waiting_days <- probability /
    (servers * mu - lambda)
  
  list(
    Stable = TRUE,
    Utilization = rho,
    WaitingHours = waiting_days * 24,
    QueueLength = lambda * waiting_days,
    ProbabilityWaiting = probability
  )
}

# ------------------------------------------------------------
# User interface
# ------------------------------------------------------------

ui <- page_navbar(
  
  title = "PortStoch",
  theme = dashboard_theme,
  fillable = FALSE,
  
  header = tags$head(
    tags$style(HTML("
      .navbar {
        border-bottom: 1px solid #29374b;
      }
      .card {
        background: #111D30;
        border: 1px solid #29374b;
        border-radius: 14px;
        margin-bottom: 16px;
      }
      .card-header {
        font-weight: 600;
      }
      .value-box {
        border-radius: 14px;
      }
      .dashboard-heading {
        padding: 22px 0 14px 0;
      }
      table.dataTable {
        color: #E2E8F0;
      }
      .dataTables_wrapper {
        color: #CBD5E1;
      }
    "))
  ),
  
  # ----------------------------------------------------------
  # Overview
  # ----------------------------------------------------------
  
  nav_panel(
    "Overview",
    
    div(
      class = "dashboard-heading",
      h2("Maritime Intelligence Dashboard"),
      p(
        "Integrated stochastic analysis of five major US ports",
        style = "color:#94A3B8;"
      )
    ),
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      
      value_box(
        "Ports studied",
        uniqueN(history$port),
        theme = "primary"
      ),
      
      value_box(
        "Monthly records",
        format(nrow(history), big.mark = ",")
      ),
      
      value_box(
        "Forecast records",
        nrow(future)
      ),
      
      value_box(
        "Validation checks",
        paste0(sum(tests$Passed), "/", nrow(tests)),
        theme = "success"
      )
    ),
    
    layout_columns(
      col_widths = c(7, 5),
      
      card(
        card_header("2026 Forecast Risk Assessment"),
        plotlyOutput("overview_risk", height = "350px")
      ),
      
      card(
        card_header("Research Framework"),
        h4("Hidden Markov Model"),
        p("Historical congestion state detection"),
        hr(),
        h4("Gaussian Process"),
        p("Dwell-time forecasting and uncertainty"),
        hr(),
        h4("Queuing Theory"),
        p("Simulation and effective capacity optimization")
      )
    ),
    
    card(
      card_header("Port Executive Summary"),
      DTOutput("overview_table")
    )
  ),
  
  # ----------------------------------------------------------
  # Historical data
  # ----------------------------------------------------------
  
  nav_panel(
    "Historical Data",
    
    selectInput(
      "historical_port",
      "Select port",
      choices = port_labels
    ),
    
    sliderInput(
      "historical_year",
      "Year range",
      min = 2009,
      max = 2025,
      value = c(2009, 2025),
      sep = ""
    ),
    
    card(
      card_header("Historical Mean Vessel Dwell Time"),
      plotlyOutput("historical_plot", height = "450px")
    ),
    
    card(
      card_header("Monthly Dataset"),
      DTOutput("historical_table")
    )
  ),
  
  # ----------------------------------------------------------
  # Hidden Markov Model
  # ----------------------------------------------------------
  
  nav_panel(
    "HMM Analysis",
    
    selectInput(
      "hmm_port",
      "Select port",
      choices = port_labels
    ),
    
    card(
      card_header("Historical Congestion States"),
      plotlyOutput("hmm_plot", height = "450px")
    ),
    
    card(
      card_header("Hidden State Distribution"),
      plotlyOutput("hmm_distribution", height = "320px")
    ),
    
    card(
      card_header("HMM Forecasting Performance"),
      DTOutput("hmm_table")
    )
  ),
  
  # ----------------------------------------------------------
  # Gaussian Process
  # ----------------------------------------------------------
  
  nav_panel(
    "GP Forecast",
    
    selectInput(
      "gp_port",
      "Select port",
      choices = port_labels
    ),
    
    card(
      card_header("Test Forecasts: 2023-2025"),
      plotlyOutput("gp_test_plot", height = "400px")
    ),
    
    card(
      card_header("2026 Forecast and Predictive Uncertainty"),
      plotlyOutput("gp_future_plot", height = "400px")
    ),
    
    card(
      card_header("Monthly Forecast and Risk Probabilities"),
      DTOutput("gp_table")
    )
  ),
  
  # ----------------------------------------------------------
  # Queuing analysis
  # ----------------------------------------------------------
  
  nav_panel(
    "Queue Analysis",
    
    selectInput(
      "queue_port",
      "Select queue-enabled port",
      choices = c(
        "Los Angeles / Long Beach" = "LA_Long_Beach",
        "Seattle" = "Seattle"
      )
    ),
    
    card(
      card_header("Mathematical vs Simulated Waiting Time"),
      plotlyOutput("queue_plot", height = "420px")
    ),
    
    card(
      card_header("Optimized Capacity Scenarios"),
      DTOutput("queue_table")
    ),
    
    p(
      "Capacity values represent hypothetical effective servers,",
      "not verified physical berth counts."
    )
  ),
  
  # ----------------------------------------------------------
  # Interactive capacity planner
  # ----------------------------------------------------------
  
  nav_panel(
    "Capacity Planner",
    
    bslib::layout_sidebar(
      
      sidebar = bslib::sidebar(
        open = "always",
        width = 320,
        
        selectInput(
          "planner_port",
          "Select port",
          choices = c(
            "Los Angeles / Long Beach" = "LA_Long_Beach",
            "Seattle" = "Seattle"
          )
        ),
        
        sliderInput(
          "demand",
          "Demand multiplier",
          min = 0.5,
          max = 2,
          value = 1,
          step = 0.05
        ),
        
        sliderInput(
          "service",
          "Service-rate multiplier",
          min = 0.5,
          max = 1.5,
          value = 1,
          step = 0.05
        ),
        
        numericInput(
          "servers",
          "Effective servers",
          value = 35,
          min = 1,
          max = 250,
          step = 1
        ),
        
        numericInput(
          "waiting_target",
          "Maximum waiting time (hours)",
          value = 6,
          min = 0.1,
          max = 48
        ),
        
        sliderInput(
          "utilization_target",
          "Maximum utilization (%)",
          min = 50,
          max = 95,
          value = 85
        )
      ),
      
      uiOutput("planner_kpis"),
      
      card(
        card_header("Scenario Stability and Recommendation"),
        uiOutput("planner_status")
      ),
      
      card(
        card_header("Capacity vs Expected Waiting Time"),
        plotlyOutput("planner_plot", height = "420px")
      ),
      
      p(
        "Live M/M/c scenario calculations.",
        "Arrival and service assumptions are adjustable.",
        "These are not real-time port measurements."
      )
    )
  ),
  
  # ----------------------------------------------------------
  # Model evaluation
  # ----------------------------------------------------------
  
  nav_panel(
    "Model Evaluation",
    
    card(
      card_header("Overall Forecasting Performance"),
      plotlyOutput("performance_plot", height = "380px")
    ),
    
    card(
      card_header("Port-Level Model Comparison"),
      DTOutput("comparison_table")
    ),
    
    card(
      card_header("Research Limitations"),
      DTOutput("limitations_table")
    )
  ),
  
  # ----------------------------------------------------------
  # Validation
  # ----------------------------------------------------------
  
  nav_panel(
    "Validation",
    
    layout_columns(
      value_box("Total checks", nrow(tests)),
      value_box(
        "Passed",
        sum(tests$Passed),
        theme = "success"
      ),
      value_box(
        "Failed",
        sum(!tests$Passed)
      )
    ),
    
    card(
      card_header("Module Validation Summary"),
      DTOutput("validation_summary")
    ),
    
    card(
      card_header("Complete Automated Check Report"),
      DTOutput("validation_table")
    )
  )
)

# ------------------------------------------------------------
# Server logic
# ------------------------------------------------------------

server <- function(input, output, session) {
  
  # Overview
  
  output$overview_risk <- renderPlotly({
    
    p <- ggplot(
      summary_data,
      aes(
        reorder(port, MeanHighRiskProbability),
        MeanHighRiskProbability * 100,
        fill = MeanHighRiskProbability
      )
    ) +
      geom_col() +
      coord_flip() +
      scale_fill_gradient(
        low = "#22C55E",
        high = "#EF4444",
        limits = c(0, 1)
      ) +
      labs(
        x = NULL,
        y = "Mean exceedance probability (%)",
        fill = "Risk"
      )
    
    make_plot(p)
  })
  
  output$overview_table <- renderDT({
    
    make_table(summary_data) |>
      formatRound(
        c(
          "MeanForecastDwell",
          "MeanHighRiskProbability",
          "ExpectedWaitingHours"
        ),
        digits = 3
      )
  })
  
  # Historical data
  
  selected_history <- reactive({
    
    req(input$historical_port, input$historical_year)
    
    history[
      port == input$historical_port &
        as.integer(format(date, "%Y")) >=
        input$historical_year[1] &
        as.integer(format(date, "%Y")) <=
        input$historical_year[2]
    ]
  })
  
  output$historical_plot <- renderPlotly({
    
    p <- ggplot(
      selected_history(),
      aes(date, meandwelldays)
    ) +
      geom_line(
        colour = "#38BDF8",
        linewidth = 0.9
      ) +
      labs(
        x = NULL,
        y = "Mean dwell time (days)"
      )
    
    make_plot(p)
  })
  
  output$historical_table <- renderDT({
    
    make_table(selected_history())
  })
  
  # HMM
  
  output$hmm_plot <- renderPlotly({
    
    req(input$hmm_port)
    
    dt <- history[port == input$hmm_port]
    
    p <- ggplot(
      dt,
      aes(date, meandwelldays)
    ) +
      geom_line(
        colour = "#64748B",
        linewidth = 0.6
      ) +
      geom_point(
        aes(colour = HMMState),
        size = 2
      ) +
      scale_colour_manual(
        values = c(
          "Low" = "#22C55E",
          "Moderate" = "#F59E0B",
          "High" = "#EF4444"
        )
      ) +
      labs(
        x = NULL,
        y = "Dwell time (days)",
        colour = "Hidden state"
      )
    
    make_plot(p)
  })
  
  output$hmm_distribution <- renderPlotly({
    
    req(input$hmm_port)
    
    dt <- history[
      port == input$hmm_port &
        !is.na(HMMState),
      .N,
      by = HMMState
    ]
    
    p <- ggplot(
      dt,
      aes(HMMState, N, fill = HMMState)
    ) +
      geom_col() +
      scale_fill_manual(
        values = c(
          "Low" = "#22C55E",
          "Moderate" = "#F59E0B",
          "High" = "#EF4444"
        )
      ) +
      labs(
        x = "Hidden state",
        y = "Historical months"
      )
    
    make_plot(p)
  })
  
  output$hmm_table <- renderDT({
    
    make_table(
      comparison[
        Model == "Hidden Markov Model"
      ]
    )
  })
  
  # Gaussian Process
  
  output$gp_test_plot <- renderPlotly({
    
    req(input$gp_port)
    
    dt <- gp_test[Port == input$gp_port]
    
    p <- ggplot(dt, aes(Date)) +
      geom_ribbon(
        aes(ymin = Lower95, ymax = Upper95),
        fill = "#38BDF8",
        alpha = 0.18
      ) +
      geom_line(
        aes(y = Actual, colour = "Actual"),
        linewidth = 0.8
      ) +
      geom_line(
        aes(y = Predicted, colour = "GP"),
        linewidth = 1
      ) +
      scale_colour_manual(
        values = c(
          "Actual" = "#E2E8F0",
          "GP" = "#38BDF8"
        )
      ) +
      labs(
        x = NULL,
        y = "Dwell time (days)",
        colour = NULL
      )
    
    make_plot(p)
  })
  
  output$gp_future_plot <- renderPlotly({
    
    req(input$gp_port)
    
    dt <- future[port == input$gp_port]
    
    p <- ggplot(dt, aes(date, predicted)) +
      geom_ribbon(
        aes(ymin = lower95, ymax = upper95),
        fill = "#38BDF8",
        alpha = 0.2
      ) +
      geom_line(
        colour = "#38BDF8",
        linewidth = 1
      ) +
      geom_point(colour = "#38BDF8") +
      geom_hline(
        aes(yintercept = HighThreshold),
        colour = "#EF4444",
        linetype = "dashed"
      ) +
      labs(
        x = NULL,
        y = "Predicted dwell time (days)"
      )
    
    make_plot(p)
  })
  
  output$gp_table <- renderDT({
    
    req(input$gp_port)
    
    dt <- future[
      port == input$gp_port,
      .(
        date,
        predicted,
        lower95,
        upper95,
        HighRiskProbability,
        RiskAlert,
        Recommendation
      )
    ]
    
    make_table(dt) |>
      formatRound(
        c("predicted", "lower95", "upper95"),
        digits = 3
      ) |>
      formatPercentage(
        "HighRiskProbability",
        digits = 2
      )
  })
  
  # Queuing
  
  output$queue_plot <- renderPlotly({
    
    req(input$queue_port)
    
    dt <- simulation[
      port == input$queue_port
    ]
    
    p <- ggplot(dt, aes(Servers)) +
      geom_errorbar(
        aes(
          ymin = WaitingCI95Lower,
          ymax = WaitingCI95Upper
        ),
        width = 0.2,
        colour = "#38BDF8"
      ) +
      geom_point(
        aes(
          y = MeanWaitingHours,
          colour = "Simulation"
        ),
        size = 3
      ) +
      geom_point(
        aes(
          y = TheoreticalWaitingHours,
          colour = "Erlang-C"
        ),
        size = 3,
        shape = 17
      ) +
      scale_colour_manual(
        values = c(
          "Simulation" = "#38BDF8",
          "Erlang-C" = "#F59E0B"
        )
      ) +
      labs(
        x = "Effective servers",
        y = "Waiting time (hours)",
        colour = NULL
      )
    
    make_plot(p)
  })
  
  output$queue_table <- renderDT({
    
    req(input$queue_port)
    
    make_table(
      capacity[port == input$queue_port]
    )
  })
  
  # Live capacity planner
  
  observeEvent(input$planner_port, {
    
    updateNumericInput(
      session,
      "servers",
      value = if (
        input$planner_port == "Seattle"
      ) 11 else 35
    )
  })
  
  planner_parameters <- reactive({
    
    req(
      input$planner_port,
      input$demand,
      input$service
    )
    
    dt <- queue_parameters[
      port == input$planner_port
    ]
    
    validate(
      need(nrow(dt) == 1, "Parameters unavailable.")
    )
    
    list(
      lambda = dt$Lambda[1] * input$demand,
      mu = dt$Mu[1] * input$service
    )
  })
  
  planner_result <- reactive({
    
    req(input$servers)
    
    validate(
      need(
        input$servers >= 1 &&
          input$servers <= 250 &&
          input$servers == floor(input$servers),
        "Enter an integer server count from 1 to 250."
      )
    )
    
    pars <- planner_parameters()
    
    calculate_queue(
      pars$lambda,
      pars$mu,
      input$servers
    )
  })
  
  output$planner_kpis <- renderUI({
    
    result <- planner_result()
    
    layout_columns(
      
      value_box(
        "Expected waiting",
        if (result$Stable) {
          paste0(
            round(result$WaitingHours, 2),
            " hrs"
          )
        } else "Unbounded"
      ),
      
      value_box(
        "Utilization",
        paste0(
          round(result$Utilization * 100, 2),
          "%"
        )
      ),
      
      value_box(
        "Expected queue length",
        if (result$Stable) {
          round(result$QueueLength, 2)
        } else "Unbounded"
      )
    )
  })
  
  optimal_servers <- reactive({
    
    pars <- planner_parameters()
    
    req(
      input$waiting_target,
      input$utilization_target
    )
    
    minimum <- floor(
      pars$lambda / pars$mu
    ) + 1
    
    if (minimum > 250) {
      return(NA_integer_)
    }
    
    for (s in minimum:250) {
      
      q <- calculate_queue(
        pars$lambda, pars$mu, s
      )
      
      if (
        q$Stable &&
        q$WaitingHours <= input$waiting_target &&
        q$Utilization <=
        input$utilization_target / 100
      ) {
        return(s)
      }
    }
    
    NA_integer_
  })
  
  output$planner_status <- renderUI({
    
    result <- planner_result()
    optimal <- optimal_servers()
    
    tagList(
      
      h4(
        if (result$Stable) {
          "Stable queuing system"
        } else {
          "Unstable queuing system"
        },
        style = paste0(
          "color:",
          if (result$Stable) "#22C55E"
          else "#EF4444"
        )
      ),
      
      p(
        "Minimum effective servers satisfying targets:",
        if (is.na(optimal)) {
          "No feasible solution within search range."
        } else optimal
      ),
      
      p(
        if (is.na(optimal)) {
          "Review demand, service and target assumptions."
        } else if (input$servers < optimal) {
          paste(
            "Additional effective servers required:",
            optimal - input$servers
          )
        } else {
          "Selected capacity satisfies the model targets."
        }
      )
    )
  })
  
  output$planner_plot <- renderPlotly({
    
    pars <- planner_parameters()
    
    minimum <- floor(
      pars$lambda / pars$mu
    ) + 1
    
    maximum <- min(
      250,
      max(
        minimum + 20,
        input$servers,
        ceiling(pars$lambda / (0.5 * pars$mu))
      )
    )
    
    validate(
      need(
        minimum <= maximum,
        "No stable capacity within search range."
      )
    )
    
    dt <- rbindlist(
      lapply(minimum:maximum, function(s) {
        
        q <- calculate_queue(
          pars$lambda, pars$mu, s
        )
        
        data.table(
          Servers = s,
          WaitingHours = q$WaitingHours
        )
      })
    )
    
    p <- ggplot(
      dt,
      aes(Servers, WaitingHours)
    ) +
      geom_line(
        colour = "#38BDF8",
        linewidth = 1
      ) +
      geom_point(colour = "#38BDF8") +
      geom_hline(
        yintercept = input$waiting_target,
        colour = "#22C55E",
        linetype = "dashed"
      ) +
      geom_vline(
        xintercept = input$servers,
        colour = "#F59E0B",
        linetype = "dashed"
      ) +
      labs(
        x = "Effective servers",
        y = "Expected waiting (hours)"
      )
    
    make_plot(p)
  })
  
  # Model evaluation
  
  output$performance_plot <- renderPlotly({
    
    p <- ggplot(
      model_performance,
      aes(
        reorder(Model, MeanRMSE),
        MeanRMSE,
        fill = Model
      )
    ) +
      geom_col() +
      coord_flip() +
      labs(
        x = NULL,
        y = "Mean RMSE (days)"
      )
    
    make_plot(p)
  })
  
  output$comparison_table <- renderDT({
    
    make_table(comparison) |>
      formatRound(
        c("MAE", "RMSE"),
        digits = 4
      )
  })
  
  output$limitations_table <- renderDT({
    
    make_table(limitations)
  })
  
  # Validation
  
  output$validation_summary <- renderDT({
    
    make_table(test_summary)
  })
  
  output$validation_table <- renderDT({
    
    make_table(tests) |>
      formatStyle(
        "Status",
        color = styleEqual(
          c("PASS", "FAIL"),
          c("#22C55E", "#EF4444")
        ),
        fontWeight = "bold"
      )
  })
}

# ------------------------------------------------------------
# Launch dashboard
# ------------------------------------------------------------

shinyApp(ui = ui, server = server)
