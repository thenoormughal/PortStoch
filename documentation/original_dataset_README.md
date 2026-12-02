# 17-year vessel-level port congestion, operational mode, and idling emissions (5 US ports, 2009–2025)

**Version 2.0.0.** **License:** CC-BY-4.0. **Source:** NOAA Marine Cadastre AIS (US Government, public domain).
**Companion papers:** Communications Earth & Environment (analysis) and Scientific Data (descriptor).

> **v2 is complete in itself.** Every file from v1.0.0 is present here, either unchanged or superseded.
> You do **not** need to download v1 as well. See the changelog at the foot of this file.

## Files

- `monthly_dwell_2015_2025.csv`, `monthly_dwell_2009_2014.csv` — Port×month dwell metrics (UniqueVessels,
  Mean/Median/Std/Min/Max DwellDays, TotalObservations, AvgVesselLength, days_ok/days_total).
- `monthly_mode_time_2015_2025.csv`, `monthly_mode_time_2009_2014.csv` — Vessel×Port×month hours in
  {anchor, berth, manoeuvre, transit, unknown_hoteling}.
- `emissions_carb_calibrated_LA.csv` — LA/Long Beach × month anchorage CO₂ (lo/mid/hi), NOₓ, PM₂.₅,
  effective (container-equivalent) ship-days. CARB-calibrated derived product; report **relative change**
  (2021 ≈ 3.3× the 2016–2019 baseline); absolute CO₂ intensity is method-dependent (band 24–69 t/ship-day,
  central 54).
- `analysis_dataset_dwell.csv` — US monthly panel: CPI (all/goods/services), NY Fed GSCPI, industrial
  production, oil price, LA dwell — inputs to the price and concentration analyses.
- `la_monthly_teu.csv` — Port of Los Angeles monthly container TEU (per-TEU normalisation).
- `port_pings.zip`, `port_pings_fgdb.zip` — curated in-port AIS pings (parquet, Hive-partitioned;
  209.5M rows total): MMSI, BaseDateTime, LAT, LON, SOG, VesselType, Length, Width, Draft, Cargo, mode.
  (Provided so every derived product regenerates without re-downloading ~1 TB of raw national files.)
- `port_mode_zones.geojson`, `noaa_anchorages.geojson` — anchor/berth zones and NOAA charted anchorage areas.
- `emission_factors.py` — IMO Fourth GHG Study Table 17 power + emission factors (transcribed, cited).

## Notes

Eras: 2015–2025 = daily national CSV; 2009–2014 = monthly File Geodatabases. Vessel type = NMEA 70–89
(cargo/tanker); 2015–2017 recovered from the `Cargo` field. Unique-vessel counts are ~25% higher in the
FGDB era (a coverage difference at the source-format boundary); this affects brief non-anchoring transits
only — dwell, anchor ship-days, the cargo/tanker split, and emissions are continuous across the seam.

## Reproduce

Pipeline: <https://github.com/ProgrmerJack/global_supply_chain_inflation_analysis> — `src/process_ais`, `src/emissions`, `src/models`, `config`.
Ten standing assert-guarded checks (`calibrated_emissions.py`, `era_seam_qc.py`, `per_teu.py`,
`ais_qc.py`, `port_call_segmentation.py`, `mode_validation.py`, `state_lp.py`, `price_robustness.py`,
`inference.py`, `unit_root.py`) regenerate every headline from this deposit alone.

## Changelog — v2.0.0 (6 August 2026)

Two corrections and one coverage completion. **Four files are superseded; the other nine are byte-identical
to v1.0.0 and are carried forward unchanged.**

**1. Census coverage completed (204/204 port-months).** Four months — 2020-07, 2020-08, 2023-03 and
2023-04 — were absent from the v1 mode-time layer and ping store because of a source-retrieval failure.
The 123 NOAA source days were re-acquired and re-processed through the identical pipeline, geometry and
mode schema; the recovered months are schema-identical and continuous with their neighbours. The 17-year
LA/LB anchorage totals rise ~2% (CO₂ 2.82 → 2.88 Mt; NOₓ 56,400 → 57,564 t; PM₂.₅ 1,505 → 1,535 t;
congested ship-days 76,966 → 78,618). **All 2021 values are unchanged**, since 2021 was already complete,
so the headline 3.3× activity ratio and the social-cost figures are unaffected.
*Affects:* `port_pings.zip` (128 → 132 partitions), `monthly_mode_time_2015_2025.csv` (+5,178 rows),
`emissions_carb_calibrated_LA.csv`.

**2. GSCPI month alignment corrected.** In v1 the `gscpi` column of `analysis_dataset_dwell.csv` was
labelled one month late: the NY Fed workbook is month-end dated and had been normalised with an offset
that rolls a month-end date *forward*, so the panel satisfied `gscpi[t] = GSCPI_true[t−1]` for all 297
months. Dates are now truncated to the calendar month and the builder asserts that no observation changes
month. Correcting this **strengthens** the published relationship (dwell–GSCPI r 0.45 → 0.51). Users who
ran their own analyses on the v1 panel should re-run them against this file.
*Affects:* `analysis_dataset_dwell.csv`. No other column changed — all 15 remaining columns are
bit-identical to v1.

**3. Documentation.** The reproduction contract is now ten standing guards rather than six.

Nothing was removed. Files unchanged from v1.0.0: `monthly_dwell_2015_2025.csv`,
`monthly_dwell_2009_2014.csv`, `monthly_mode_time_2009_2014.csv`, `la_monthly_teu.csv`,
`port_pings_fgdb.zip`, `port_mode_zones.geojson`, `noaa_anchorages.geojson`, `emission_factors.py`.
