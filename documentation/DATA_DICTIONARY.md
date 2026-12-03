# Data dictionary

Monthly file: `data/processed/portstoch_monthly.csv`. Grain: port × month. 1,016 rows, 37 fields. Descriptions are semantic summaries; consult preprocessing code for exact derived ratios and denominators. Missing values are not zeros.

| Field | Meaning |
|---|---|
| Port | Port identifier |
| Date | Month start date |
| SourceEra | Historical or modern source era |
| ObservedVessels | Vessels in mode aggregation |
| TotalAnchorHours | Anchor hours |
| TotalBerthHours | Berth hours |
| TotalManoeuvreHours | Manoeuvre hours |
| TotalTransitHours | Transit hours |
| UnknownHotelingHours | Unknown hoteling hours |
| TotalModeHours | Total mode hours |
| MeanAnchorHours | Mean anchor hours |
| MeanBerthHours | Mean berth hours |
| AnchoringVessels | Vessels with anchoring |
| BerthingVessels | Vessels with berthing |
| DaysInMonth | Calendar days |
| AnchorShipDays | Anchor hours expressed in ship-days |
| BerthShipDays | Berth hours expressed in ship-days |
| AnchorageRatio | Anchorage ratio (derived) |
| MeanAnchoredOccupancy | Mean anchored occupancy proxy |
| MeanBerthOccupancy | Mean berth occupancy proxy |
| AnchoringPercentage | Anchoring percentage |
| YearMonth | Year-month identifier |
| UniqueVessels | Unique vessels in dwell aggregation |
| MeanDwellDays | Mean dwell days (model target) |
| MedianDwellDays | Median dwell days |
| StdDwellDays | Standard deviation of dwell days |
| MinDwellDays | Minimum dwell days |
| MaxDwellDays | Maximum dwell days |
| TotalObservations | Source observation count |
| AvgVesselLength | Average vessel length |
| PortName | Display port name |
| days_ok | Days with usable source data |
| days_total | Total source days |
| QuarantinedRecords | Quarantined record count |
| ExcludedAnchorHours | Excluded anchor hours |
| ExcludedBerthHours | Excluded berth hours |
| DataQualityFlag | Quality flag |

Raw normalized AIS views include MMSI, UTC timestamp, coordinates, speed, vessel attributes, port, mode and source era. Queue outputs use rates per day and waiting hours; GP and HMM dwell forecasts use days. Risk probabilities are fractions between zero and one.
