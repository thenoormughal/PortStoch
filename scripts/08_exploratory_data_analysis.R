
# =====================================================
# Project: PortStoch
# File: 08_exploratory_data_analysis.R
# Purpose: Exploratory Data Analysis
# =====================================================

library(data.table)
library(ggplot2)
library(lubridate)
library(scales)
library(corrplot)

dir.create("plots/eda",
           recursive = TRUE,
           showWarnings = FALSE)

dir.create("results/eda",
           recursive = TRUE,
           showWarnings = FALSE)

# -----------------------------------------------------
# 1. Load validated datasets
# -----------------------------------------------------

monthly <- fread(
  "data/processed/portstoch_monthly.csv"
)

yearly <- fread(
  "results/raw_ais_yearly_coverage.csv"
)

ports <- fread(
  "results/raw_ais_port_coverage.csv"
)

modes <- fread(
  "results/ais_mode_distribution.csv"
)

validation <- fread(
  "results/ais_validation_report.csv"
)

monthly[, Date := as.IDate(Date)]
monthly[, Year := year(Date)]
monthly[, Month := month(Date)]

setorder(monthly, Port, Date)

cat("\nDatasets loaded successfully\n")

# -----------------------------------------------------
# 2. Research visualization theme
# -----------------------------------------------------

theme_portstoch <- theme_minimal(
  base_size = 13
) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 17,
      colour = "#142B49"
    ),
    plot.subtitle = element_text(
      colour = "#64748B"
    ),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.background = element_rect(
      fill = "white",
      colour = NA
    )
  )

save_plot <- function(plot, filename,
                      width = 12, height = 7) {
  
  ggsave(
    filename = file.path("plots/eda", filename),
    plot = plot,
    width = width,
    height = height,
    dpi = 300,
    bg = "white"
  )
  
  cat("Saved:", filename, "\n")
}

# -----------------------------------------------------
# 3. Annual AIS observations
# -----------------------------------------------------

p1 <- ggplot(
  yearly,
  aes(
    x = factor(source_year),
    y = records,
    fill = source_era
  )
) +
  geom_col() +
  scale_y_continuous(
    labels = label_number(
      scale = 1e-6,
      suffix = "M"
    )
  ) +
  scale_fill_manual(
    values = c(
      "CSV" = "#2563EB",
      "FGDB" = "#0D9488"
    )
  ) +
  labs(
    title = "Historical Maritime AIS Observations",
    subtitle = "Raw observations from 2009 to 2025",
    x = "Source Year",
    y = "AIS Observations",
    fill = "Data Source"
  ) +
  theme_portstoch +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

save_plot(p1, "01_annual_ais_observations.png")

# -----------------------------------------------------
# 4. Port-wise observations
# -----------------------------------------------------

p2 <- ggplot(
  ports,
  aes(
    x = reorder(port, observations),
    y = observations
  )
) +
  geom_col(fill = "#2563EB") +
  coord_flip() +
  scale_y_continuous(
    labels = label_number(
      scale = 1e-6,
      suffix = "M"
    )
  ) +
  labs(
    title = "Validated AIS Observations by Port",
    subtitle = "Comparison of five major US ports",
    x = "Port",
    y = "Validated Observations"
  ) +
  theme_portstoch

save_plot(p2, "02_port_observations.png")

# -----------------------------------------------------
# 5. Monthly congestion trends
# -----------------------------------------------------

p3 <- ggplot(
  monthly,
  aes(
    x = Date,
    y = AnchorageRatio,
    colour = Port
  )
) +
  geom_line(linewidth = 0.7) +
  facet_wrap(
    ~ Port,
    ncol = 2
  ) +
  scale_y_continuous(
    labels = label_percent()
  ) +
  labs(
    title = "Monthly Anchorage Ratio Trends",
    subtitle = "Anchorage-based congestion proxy",
    x = "Year",
    y = "Anchorage Ratio"
  ) +
  theme_portstoch +
  theme(legend.position = "none")

save_plot(
  p3,
  "03_monthly_congestion_trends.png",
  14, 9
)

# -----------------------------------------------------
# 6. Anchorage occupancy
# -----------------------------------------------------

p4 <- ggplot(
  monthly,
  aes(
    x = Date,
    y = MeanAnchoredOccupancy,
    colour = Port
  )
) +
  geom_line(linewidth = 0.7) +
  facet_wrap(
    ~ Port,
    scales = "free_y",
    ncol = 2
  ) +
  labs(
    title = "Estimated Anchorage Occupancy",
    subtitle = "Average anchored vessels based on ship-hours",
    x = "Year",
    y = "Estimated Average Anchored Vessels"
  ) +
  theme_portstoch +
  theme(legend.position = "none")

save_plot(
  p4,
  "04_anchorage_occupancy.png",
  14, 9
)

# -----------------------------------------------------
# 7. Monthly vessel dwell time
# -----------------------------------------------------

p5 <- ggplot(
  monthly,
  aes(
    x = Date,
    y = MeanDwellDays,
    colour = Port
  )
) +
  geom_line(linewidth = 0.7) +
  facet_wrap(
    ~ Port,
    scales = "free_y",
    ncol = 2
  ) +
  labs(
    title = "Monthly Mean Vessel Dwell Time",
    subtitle = "Historical port dwell-time comparison",
    x = "Year",
    y = "Mean Dwell Time (Days)"
  ) +
  theme_portstoch +
  theme(legend.position = "none")

save_plot(
  p5,
  "05_monthly_dwell_time.png",
  14, 9
)

# -----------------------------------------------------
# 8. Operational mode distribution
# -----------------------------------------------------

modes[, ModeShare :=
        observations / sum(observations),
      by = .(source_era, port)]

p6 <- ggplot(
  modes,
  aes(
    x = port,
    y = ModeShare,
    fill = mode
  )
) +
  geom_col() +
  facet_wrap(~ source_era) +
  scale_y_continuous(
    labels = label_percent()
  ) +
  labs(
    title = "Vessel Operational Mode Distribution",
    subtitle = "Share of AIS observations, not elapsed time",
    x = "Port",
    y = "Observation Share",
    fill = "Operational Mode"
  ) +
  theme_portstoch +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

save_plot(
  p6,
  "06_operational_mode_distribution.png"
)

# -----------------------------------------------------
# 9. Seasonal congestion patterns
# -----------------------------------------------------

seasonal <- monthly[, .(
  MeanAnchorageRatio = mean(
    AnchorageRatio,
    na.rm = TRUE
  ),
  MeanDwell = mean(
    MeanDwellDays,
    na.rm = TRUE
  )
), by = .(Port, SourceEra, Month)]

fwrite(
  seasonal,
  "results/eda/seasonal_statistics.csv"
)

p7 <- ggplot(
  seasonal,
  aes(
    x = Month,
    y = MeanAnchorageRatio,
    colour = Port
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~ SourceEra) +
  scale_x_continuous(
    breaks = 1:12,
    labels = month.abb
  ) +
  scale_y_continuous(
    labels = label_percent()
  ) +
  labs(
    title = "Seasonal Port Congestion Patterns",
    subtitle = "Average monthly anchorage ratios by source era",
    x = "Calendar Month",
    y = "Mean Anchorage Ratio",
    colour = "Port"
  ) +
  theme_portstoch

save_plot(
  p7,
  "07_seasonal_congestion.png"
)

# -----------------------------------------------------
# 10. Pandemic-period comparison
# -----------------------------------------------------

pandemic <- monthly[
  Year >= 2018 & Year <= 2025
]

pandemic[, Period := fifelse(
  Year <= 2019,
  "Pre-Pandemic",
  fifelse(
    Year <= 2022,
    "Pandemic / Disruption",
    "Post-2022"
  )
)]

pandemic[, Period := factor(
  Period,
  levels = c(
    "Pre-Pandemic",
    "Pandemic / Disruption",
    "Post-2022"
  )
)]

p8 <- ggplot(
  pandemic,
  aes(
    x = Period,
    y = MeanDwellDays,
    fill = Period
  )
) +
  geom_boxplot(
    outlier.alpha = 0.4
  ) +
  facet_wrap(
    ~ Port,
    scales = "free_y"
  ) +
  labs(
    title = "Port Dwell Time Across Pandemic Periods",
    subtitle = "Descriptive comparison of 2018–2025",
    x = NULL,
    y = "Mean Dwell Time (Days)"
  ) +
  theme_portstoch +
  theme(
    legend.position = "none",
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )

save_plot(
  p8,
  "08_pandemic_period_comparison.png",
  14, 9
)

# -----------------------------------------------------
# 11. Correlation analysis
# -----------------------------------------------------

features <- c(
  "ObservedVessels",
  "TotalAnchorHours",
  "TotalBerthHours",
  "MeanAnchorHours",
  "MeanBerthHours",
  "AnchorageRatio",
  "MeanAnchoredOccupancy",
  "MeanBerthOccupancy",
  "MeanDwellDays"
)

available_features <- intersect(
  features,
  names(monthly)
)

numeric_data <- monthly[
  , ..available_features
]

correlation <- cor(
  numeric_data,
  use = "pairwise.complete.obs",
  method = "spearman"
)

write.csv(
  correlation,
  "results/eda/correlation_matrix.csv"
)

png(
  "plots/eda/09_correlation_matrix.png",
  width = 3000,
  height = 2600,
  res = 300
)

corrplot(
  correlation,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  number.cex = 0.65,
  diag = FALSE,
  mar = c(0, 0, 2, 0)
)

title("Spearman Feature Correlation")

dev.off()

# -----------------------------------------------------
# 12. Data validation retention
# -----------------------------------------------------

p9 <- ggplot(
  validation,
  aes(
    x = source_era,
    y = retention_percentage,
    fill = source_era
  )
) +
  geom_col(width = 0.55) +
  geom_text(
    aes(
      label = paste0(
        round(retention_percentage, 4),
        "%"
      )
    ),
    vjust = -0.5
  ) +
  scale_y_continuous(
    limits = c(0, 105)
  ) +
  labs(
    title = "AIS Data Validation and Retention",
    x = "Data Source",
    y = "Retention (%)"
  ) +
  theme_portstoch +
  theme(legend.position = "none")

save_plot(
  p9,
  "10_data_retention.png"
)

# -----------------------------------------------------
# 13. Port-level descriptive statistics
# -----------------------------------------------------

statistics <- monthly[, .(
  
  Months = uniqueN(Date),
  
  AverageObservedVessels = mean(
    ObservedVessels,
    na.rm = TRUE
  ),
  
  AverageDwellDays = mean(
    MeanDwellDays,
    na.rm = TRUE
  ),
  
  MedianDwellDays = median(
    MeanDwellDays,
    na.rm = TRUE
  ),
  
  SDDwellDays = sd(
    MeanDwellDays,
    na.rm = TRUE
  ),
  
  AverageAnchorageRatio = mean(
    AnchorageRatio,
    na.rm = TRUE
  ),
  
  AverageAnchorageOccupancy = mean(
    MeanAnchoredOccupancy,
    na.rm = TRUE
  ),
  
  AverageBerthOccupancy = mean(
    MeanBerthOccupancy,
    na.rm = TRUE
  )
  
), by = .(Port, SourceEra)]

fwrite(
  statistics,
  "results/eda/port_descriptive_statistics.csv"
)

print(statistics)

# -----------------------------------------------------
# 14. Missing data audit
# -----------------------------------------------------

missing_report <- data.table(
  Feature = names(monthly),
  Missing = colSums(is.na(monthly)),
  MissingPercentage = round(
    100 * colSums(is.na(monthly)) /
      nrow(monthly),
    4
  )
)

fwrite(
  missing_report,
  "results/eda/eda_missing_values.csv"
)

# -----------------------------------------------------
# 15. Final EDA report
# -----------------------------------------------------

cat("\n====================================\n")
cat("PORTSTOCH EXPLORATORY DATA ANALYSIS\n")
cat("====================================\n")

cat("Monthly dataset rows:",
    nrow(monthly), "\n")

cat("Total ports:",
    uniqueN(monthly$Port), "\n")

cat("Graphs generated:",
    length(list.files(
      "plots/eda",
      pattern = "\\.png$"
    )), "\n")

cat("\nEDA COMPLETED SUCCESSFULLY\n")
