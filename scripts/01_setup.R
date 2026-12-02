# =====================================================
# Project: PortStoch
# File: 01_setup.R
# Purpose: Environment Setup and Package Installation
# =====================================================

options(repos = c(CRAN = "https://cloud.r-project.org"))

packages <- c(
  "tidyverse",
  "data.table",
  "lubridate",
  "depmixS4",
  "queueing",
  "simmer",
  "kernlab",
  "forecast",
  "Metrics",
  "ggplot2",
  "plotly",
  "shiny",
  "DT",
  "corrplot",
  "patchwork",
  "jsonlite",
  "httr",
  "testthat",
  "knitr",
  "rmarkdown"
)

# Install missing packages

installed <- rownames(installed.packages())

missing_packages <- setdiff(packages, installed)

if (length(missing_packages) > 0) {
  install.packages(
    missing_packages,
    dependencies = NA
  )
}

# Verify packages

package_status <- sapply(
  packages,
  requireNamespace,
  quietly = TRUE
)

# Create verification report

setup_report <- data.frame(
  Package = packages,
  Installed = as.logical(package_status),
  Version = sapply(packages, function(pkg) {
    if (requireNamespace(pkg, quietly = TRUE)) {
      as.character(packageVersion(pkg))
    } else {
      "Not Installed"
    }
  })
)

print(setup_report)

# Save installation report

dir.create(
  "results",
  showWarnings = FALSE
)

write.csv(
  setup_report,
  "results/package_installation_report.csv",
  row.names = FALSE
)

# Save environment information

capture.output(
  sessionInfo(),
  file = "documentation/environment_info.txt"
)

# Final verification

if (all(package_status)) {
  cat("\nALL PACKAGES INSTALLED SUCCESSFULLY\n")
} else {
  cat("\nMISSING PACKAGES:\n")
  print(names(package_status)[!package_status])
}

cat("\nPortStoch Environment Setup Completed\n")