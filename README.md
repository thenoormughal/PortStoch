# PortStoch
**An Integrated Stochastic Framework for Maritime Traffic Prediction and Port Congestion Optimization Using R**

PortStoch combines historical congestion-state detection, probabilistic dwell-time forecasting and hypothetical queue-capacity planning for Houston, Los Angeles/Long Beach, New York/New Jersey, Savannah and Seattle.

## Results
- 1,016 monthly records (2009–2025); 180 test observations per forecasting approach across five ports.
- Gaussian Process mean port RMSE: 0.3373 days; persistence: 0.3641; seasonal naive: 0.4472; HMM: 0.4545.
- GP beats persistence on RMSE in four ports; HMM in three. GP interval coverage: 176/180 (97.78%).
- 240 discrete-event simulation replications; all eight scenario confidence intervals contain theoretical mean waiting time.
- 46/46 automated structural checks passed; 15 saved model artifacts; 60 fixed-origin 2026 forecasts.

| Port | Standard mathematical capacity | Simulation-supported tested capacity | Theoretical waiting at standard capacity (hours) |
|---|---:|---:|---:|
| LA/Long Beach | 33 | 35 | 1.1813 |
| Seattle | 11 | 11 | 3.8667 |

These are effective-server scenarios, not physical berth counts or measured improvements.

## Quick start
Open the repository root in RStudio. Run `source("scripts/01_setup.R")` to install dependencies and `install.packages("bslib")` if needed. With generated results present, launch `shiny::runApp("dashboard", launch.browser = TRUE)`. For full reproduction follow [commands](documentation/COMMANDS.txt) and [user guide](documentation/USER_GUIDE.md).

## Repository layout
`data/raw`: source data (download locally); `data/processed`: monthly data and DuckDB views; `scripts`: analysis pipeline; `models`: fitted RDS objects; `results`: CSV evidence; `plots`: figures; `dashboard`: Shiny application; `documentation`: technical guides; `report` and `presentation`: academic deliverables.

## Technical documentation
- [Methodology](documentation/METHODOLOGY.md)
- [Mathematical formulation](documentation/MATHEMATICAL_FORMULATION.md)
- [Data dictionary](documentation/DATA_DICTIONARY.md)
- [Architecture](documentation/ARCHITECTURE.md)

## Data attribution
Source dataset: *17-year vessel-level port congestion, operational mode, and idling emissions (5 US ports, 2009–2025)*, version 2.0.0, [Zenodo record 21820262](https://zenodo.org/records/21820262), CC BY 4.0; underlying NOAA Marine Cadastre AIS. Retain source attribution when redistributing derived data. Dataset license does not establish a software license for this repository.

## Limitations
Historical AIS coverage and mode inconsistencies, time-only GP, fixed three-state HMM, January 2025 queue proxies, Poisson/exponential assumptions, and rule-based integration limit generalization. Forecasts are not validated against 2026 observations. Structural test success is not predictive accuracy. Retrospective best-model rankings are not independently tested selection rules.
