# TSF Omnibus Study — Analysis Scripts

**Stage 1 Registered Report**  
Target Journal: *Journal of Behavioral and Experimental Finance*

---

## Purpose

This repository contains the preregistered R scripts for the Temporal Structural Forecasting (TSF) omnibus study. These scripts document the complete analysis methodology for peer review validation.

**Note:** This is a Stage 1 submission. Data files are not included at this stage. Input file placeholders will be replaced with actual data upon Stage 2 acceptance and full replication materials will be provided at that time.

---

## Script Inventory

| Script | Version | Studies Supported | Description |
|--------|---------|-------------------|-------------|
| `signal_validation_v3_1.R` | 3.1 | 1a, 2a, 2b, 3b | Core TSF signal validation across all entry/exit configurations |
| `shock_validation_v2_0.R` | 2.0 | 1b | Structural integrity analysis across 14 market shock events |
| `control_benchmark_v3_0.R` | 3.0 | 2b, 3a, 3b | Technical and calendar benchmark strategies |
| `factor_validation_v4_1.R` | 4.1 | 4 | Factor portfolio timing with TSF signals |

---

## Study Mapping

**Paper 1: Signal Detection**
- Study 1a: TSF signal  accuracy → `signal_validation`
- Study 1b: Structural integrity during shocks → `shock_validation`

**Paper 2: Signal Profitability**
- Study 2a: TSF  trading returns → `signal_validation`
- Study 2b: TSF vs. technical benchmarks → `signal_validation` + `control_benchmark`

**Paper 3: Exit Strategy Optimization**
- Study 3a: Exit strategy comparison → `control_benchmark`
- Study 3b: Patience gradient validation → `signal_validation` + `control_benchmark`

**Paper 4: Factor Portfolio Timing**
- Study 4: TSF timing with factor portfolios → `factor_validation`

---

## Input File Specifications

All scripts expect CSV files with the following structure:

### Price Data (`PLACEHOLDER_BENCHMARK_PRICES.csv`)
| Column | Type | Description |
|--------|------|-------------|
| `forecast_id` | character | Stock ticker |
| `date` | character | Date in MM/DD/YY format |
| `value` | numeric | Closing price |

### Forecast Data (`all_forecasts_final_monthly.csv`)
| Column | Type | Description |
|--------|------|-------------|
| `forecast_id` | character | Stock ticker |
| `date` | character | Date in MM/DD/YY format |
| `value` | numeric | Actual price |
| `ci85_low`, `ci85_high` | numeric | 85% confidence interval bounds |
| `ci90_low`, `ci90_high` | numeric | 90% confidence interval bounds |
| `ci95_low`, `ci95_high` | numeric | 95% confidence interval bounds |
| `fv_mean_smape_c` | numeric | Forecast validation score |

---

## Configuration Parameters

### Study Periods
- **GFC-Era:** 2006-01-01 to 2015-12-31
- **Post-GFC:** 2016-01-01 to 2025-12-31
- **Full Period:** 2006-01-01 to 2025-12-31

### Position Sizes
5%, 10%, 15%, 20% of available capital

### Patience Gradient (Exit Strategy)
| Days Held | Target Return |
|-----------|---------------|
| 0–59 | 15% |
| 60–89 | 10% |
| 90–119 | 5% |
| 120–179 | 2% |
| 180+ | 0% (forced exit) |

### Confidence Bands
85%, 90%, 95%

---

## Dependencies

**R Version:** 4.0+

**Required Packages:**
- `data.table` — Data manipulation
- `openxlsx` — Excel output formatting
- `zoo` — Rolling calculations (control_benchmark only)

Install via:
```r
install.packages(c("data.table", "openxlsx", "zoo"))
```

---

## Outputs

Each script generates:

| Script | Output Directory | Contents |
|--------|------------------|----------|
| `signal_validation` | `output_signal_validation/` | Excel summaries (GROSS/NET), equity curves, event histograms |
| `shock_validation` | `output_{STRATEGY}_{cadence}_events/` | Event summary tables, statistical summaries by confidence band |
| `control_benchmark` | `benchmark_results_{position}/` | Excel summaries (GROSS/NET), period-level CSVs |
| `factor_validation` | `output_{STRATEGY}_{cadence}_RB{freq}/` | Excel summaries, event logs, equity curves |

---

## Placeholder Files

The following input file references are placeholders to be updated at Stage 2:

- `PLACEHOLDER_BENCHMARK_PRICES.csv` — Will contain price data for the 346-stock S&P 500 universe
- `all_forecasts_final_monthly.csv` — Will contain TSF model forecasts with confidence intervals

---

## License

This repository is provided for peer review purposes. Full licensing terms will accompany the Stage 2 replication package.

---

## Contact

[Author information to be added upon acceptance]
