# System architecture
```mermaid
flowchart TD
 A[Zenodo NOAA AIS-derived dataset] --> B[Download and quality audit]
 B --> C[Monthly preprocessing]
 B --> D[DuckDB normalized AIS views]
 C --> E[HMM state detection]
 C --> F[GP dwell forecasting]
 D --> G[January 2025 episode reconstruction]
 G --> H[Queue parameters and Erlang C]
 H --> I[Discrete event simulation and optimization]
 E --> J[Rule-based integration]
 F --> J
 I --> J
 J --> K[Final validation and CSV outputs]
 K --> L[Shiny dashboard]
 H --> M[Live hypothetical capacity calculator]
 M --> L
```
R scripts perform offline computation; CSV and RDS artifacts persist results. The dashboard reads saved CSVs and computes queue scenarios interactively. It does not retrain models or fetch live AIS. Integration combines evidence for decision support rather than fitting a joint stochastic model.
