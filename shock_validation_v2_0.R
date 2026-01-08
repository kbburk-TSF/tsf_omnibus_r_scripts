# ==============================================================================
# shock_validation_v2_0.R
# Version: 2.0
# Date: 2025-01-08
#
# STUDY 2: STRUCTURAL INTEGRITY ANALYSIS ACROSS MARKET SHOCKS
# Optimized from Market_Shock_Analysis.R v4.2
#
# VERSION HISTORY:
#   v2.0  - ADDED: "quarterly" option for REFIT_CADENCE
#   v1.1  - Optimizations: data.table, vectorized OOB, batch processing
#
# Optimizations:
#   - data.table instead of dplyr
#   - Vectorized OOB detection (no mapply)
#   - Batch processing of evaluation tables
#   - Vectorized binomial tests (no rowwise)
#
# Logic preserved EXACTLY from v4.2:
#   - OOB: value < lower → "lower", value > upper → "upper", else "in_bounds"
#   - Consecutive: rle on binary OOB, max run of 1s
#   - Baseline: mean + 2*sd (excluding event months)
#   - Severity: Pass/Marginal(<=10%)/Moderate(<=25%)/Severe(<=50%)/Catastrophic
#   - Binomial: binom.test(Pass, n_stocks, p=0.50, alternative="greater")
# ==============================================================================

# ==============================================================================
# CONFIGURATION
# ==============================================================================

STRATEGY_NAME <- "ALL_FORECASTS"
REFIT_CADENCE <- "monthly"  # "weekly", "monthly", or "quarterly"
INPUT_FILE <- "all_forecasts_final_monthly.csv"

# Output directory matches other scripts: output_{STRATEGY}_{cadence}_events
OUTPUT_DIR <- paste0("output_", STRATEGY_NAME, "_", REFIT_CADENCE, "_events")
OUTPUT_PREFIX <- paste0(REFIT_CADENCE, "_all")

# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
})

if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR)

cat("==============================================================================\n")
cat("SHOCK VALIDATION - VECTORIZED v2.0\n")
cat(sprintf("INPUT: %s\n", INPUT_FILE))
cat(sprintf("OUTPUT: %s/\n", OUTPUT_DIR))
cat("==============================================================================\n\n")

# ==============================================================================
# 1. LOAD DATA AND DEFINE PARAMETERS
# ==============================================================================

cat("Step 1: Loading data...\n")
dt <- fread(INPUT_FILE)
dt[, date := as.Date(date)]
dt[, year_month := format(date, "%Y-%m")]

# Universal thresholds (EXACT from v4.2)
thresholds <- data.table(
  band = c(85L, 90L, 95L),
  threshold_total = c(12L, 8L, 5L),
  threshold_consecutive = c(6L, 5L, 4L)
)

# 14 Events (EXACT from v4.2)
events <- list(
  Subprime = list(name = "Subprime", date = "Aug 2007", prior = "2007-07", event = "2007-08", after = "2007-09"),
  BearStearns = list(name = "BearStearns", date = "Mar 2008", prior = "2008-02", event = "2008-03", after = "2008-04"),
  Lehman = list(name = "Lehman", date = "Sep 2008", prior = "2008-08", event = "2008-09", after = "2008-10"),
  March2009 = list(name = "March2009", date = "Mar 2009", prior = "2009-02", event = "2009-03", after = "2009-04"),
  FlashCrash = list(name = "FlashCrash", date = "May 2010", prior = "2010-04", event = "2010-05", after = "2010-06"),
  DebtDowngrade = list(name = "DebtDowngrade", date = "Aug 2011", prior = "2011-07", event = "2011-08", after = "2011-09"),
  EuroDebt = list(name = "EuroDebt", date = "Nov 2011", prior = "2011-10", event = "2011-11", after = "2011-12"),
  China = list(name = "China", date = "Aug 2015", prior = "2015-07", event = "2015-08", after = "2015-09"),
  Brexit = list(name = "Brexit", date = "Jun 2016", prior = "2016-05", event = "2016-06", after = "2016-07"),
  Volmageddon = list(name = "Volmageddon", date = "Feb 2018", prior = "2018-01", event = "2018-02", after = "2018-03"),
  COVID = list(name = "COVID", date = "Mar 2020", prior = "2020-02", event = "2020-03", recovery1 = "2020-04", recovery2 = "2020-05"),
  Russia = list(name = "Russia", date = "Feb 2022", prior = "2022-01", event = "2022-02", after = "2022-03"),
  SVB = list(name = "SVB", date = "Mar 2023", prior = "2023-02", event = "2023-03", after = "2023-04"),
  YenCarry = list(name = "YenCarry", date = "Aug 2024", prior = "2024-07", event = "2024-08", after = "2024-09")
)

# Build event periods table
event_periods <- rbindlist(lapply(names(events), function(evt_name) {
  evt <- events[[evt_name]]
  if (evt_name == "COVID") {
    data.table(
      Event = evt$name, Event_Date = evt$date,
      year_month = c(evt$prior, evt$event, evt$recovery1, evt$recovery2),
      month_type = c("Prior", "Event", "Recovery1", "Recovery2")
    )
  } else {
    data.table(
      Event = evt$name, Event_Date = evt$date,
      year_month = c(evt$prior, evt$event, evt$after),
      month_type = c("Prior", "Event", "After")
    )
  }
}))

# Get all event months for baseline exclusion (EXACT from v4.2)
event_months <- character(0)
for (evt in events) {
  event_months <- c(event_months, unlist(evt[!names(evt) %in% c("name", "date")]))
}
event_months <- unique(event_months)

stocks <- unique(dt$forecast_id)
n_stocks <- length(stocks)

cat(sprintf("Data loaded. Records: %d | Stocks: %d\n\n", nrow(dt), n_stocks))

# ==============================================================================
# 2. COMPUTE MONTHLY METRICS
# ==============================================================================

cat("Step 2: Computing monthly metrics...\n")

# Vectorized OOB detection - EXACT logic from v4.2:
#   value < lower → "lower"
#   value > upper → "upper"
#   else → "in_bounds"
dt[, `:=`(
  oob_85 = fifelse(value < ci85_low, "lower", fifelse(value > ci85_high, "upper", "in_bounds")),
  oob_90 = fifelse(value < ci90_low, "lower", fifelse(value > ci90_high, "upper", "in_bounds")),
  oob_95 = fifelse(value < ci95_low, "lower", fifelse(value > ci95_high, "upper", "in_bounds"))
)]

# Max consecutive OOB - EXACT logic from v4.2:
#   if empty or all in_bounds → 0
#   binary: 1 if OOB, 0 if in_bounds
#   rle to find max run of 1s
#   if infinite → 0
calc_max_consecutive <- function(oob_vector) {
  if (length(oob_vector) == 0 || all(oob_vector == "in_bounds")) return(0L)
  binary <- ifelse(oob_vector != "in_bounds", 1L, 0L)
  rle_result <- rle(binary)
  ones_idx <- which(rle_result$values == 1L)
  if (length(ones_idx) == 0) return(0L)
  max_run <- max(rle_result$lengths[ones_idx])
  if (is.infinite(max_run)) return(0L)
  as.integer(max_run)
}

# Compute monthly metrics for each band
monthly_85 <- dt[, .(
  total_oob = sum(oob_85 != "in_bounds"),
  max_consecutive_oob = calc_max_consecutive(oob_85)
), by = .(forecast_id, year_month)][, band := 85L]

monthly_90 <- dt[, .(
  total_oob = sum(oob_90 != "in_bounds"),
  max_consecutive_oob = calc_max_consecutive(oob_90)
), by = .(forecast_id, year_month)][, band := 90L]

monthly_95 <- dt[, .(
  total_oob = sum(oob_95 != "in_bounds"),
  max_consecutive_oob = calc_max_consecutive(oob_95)
), by = .(forecast_id, year_month)][, band := 95L]

monthly_metrics <- rbindlist(list(monthly_85, monthly_90, monthly_95))
setkey(monthly_metrics, forecast_id, year_month, band)

cat("  Monthly metrics computed.\n\n")

# ==============================================================================
# 3. CALCULATE INDIVIDUAL BASELINES
# ==============================================================================

cat("Step 3: Calculating individual baselines...\n")

# Exclude event months - EXACT from v4.2
baseline_data <- monthly_metrics[!year_month %in% event_months]

# baseline_upper = mean + 2*sd - EXACT from v4.2
individual_baselines <- baseline_data[, .(
  baseline_mean_total = mean(total_oob, na.rm = TRUE),
  baseline_sd_total = sd(total_oob, na.rm = TRUE),
  baseline_mean_consecutive = mean(max_consecutive_oob, na.rm = TRUE),
  baseline_sd_consecutive = sd(max_consecutive_oob, na.rm = TRUE)
), by = .(forecast_id, band)]

# Handle NA in sd (can occur if only 1 observation) - set to 0
individual_baselines[is.na(baseline_sd_total), baseline_sd_total := 0]
individual_baselines[is.na(baseline_sd_consecutive), baseline_sd_consecutive := 0]

individual_baselines[, `:=`(
  baseline_upper_total = baseline_mean_total + 2 * baseline_sd_total,
  baseline_upper_consecutive = baseline_mean_consecutive + 2 * baseline_sd_consecutive
)]

setkey(individual_baselines, forecast_id, band)
cat("  Individual baselines calculated.\n\n")

# ==============================================================================
# 4. CREATE EVALUATION TABLES
# ==============================================================================

cat("Step 4: Creating evaluation tables...\n")

# Join monthly metrics with event periods
eval_base <- monthly_metrics[event_periods, on = "year_month", allow.cartesian = TRUE, nomatch = NULL]
eval_base <- eval_base[individual_baselines, on = .(forecast_id, band), nomatch = NULL]
eval_base <- eval_base[thresholds, on = "band", nomatch = NULL]

# Calculate pass/fail - EXACT logic from v4.2:
#   Baseline: oob <= baseline_upper (per stock)
#   Universal: oob <= threshold (fixed per band)
eval_base[, `:=`(
  passed_baseline_total = total_oob <= baseline_upper_total,
  passed_baseline_consecutive = max_consecutive_oob <= baseline_upper_consecutive,
  passed_universal_total = total_oob <= threshold_total,
  passed_universal_consecutive = max_consecutive_oob <= threshold_consecutive
)]

# Severity calculation - EXACT from v4.2:
#   deviation = max(0, oob - threshold)
#   pct_over = (deviation / threshold) * 100 if exceeded, else 0
#   Pass if passed
#   Marginal if pct_over <= 10
#   Moderate if pct_over <= 25
#   Severe if pct_over <= 50
#   Catastrophic otherwise
calc_severity <- function(oob_val, threshold_val, passed) {
  deviation <- pmax(0, oob_val - threshold_val)
  # Avoid division by zero
  pct_over <- fifelse(threshold_val > 0 & oob_val > threshold_val, 
                       (deviation / threshold_val) * 100, 0)
  fifelse(passed, "Pass",
    fifelse(pct_over <= 10, "Marginal",
      fifelse(pct_over <= 25, "Moderate",
        fifelse(pct_over <= 50, "Severe", "Catastrophic"))))
}

eval_base[, `:=`(
  severity_baseline_total = calc_severity(total_oob, baseline_upper_total, passed_baseline_total),
  severity_baseline_consecutive = calc_severity(max_consecutive_oob, baseline_upper_consecutive, passed_baseline_consecutive),
  severity_universal_total = calc_severity(total_oob, threshold_total, passed_universal_total),
  severity_universal_consecutive = calc_severity(max_consecutive_oob, threshold_consecutive, passed_universal_consecutive)
)]

# Aggregation function - matches v4.2 output structure
aggregate_eval <- function(dt, pass_col, severity_col) {
  result <- dt[, .(
    Pass = sum(get(pass_col)),
    Total_fail = sum(!get(pass_col)),
    Marginal = sum(get(severity_col) == "Marginal"),
    Moderate = sum(get(severity_col) == "Moderate"),
    Severe = sum(get(severity_col) == "Severe"),
    Catastrophic = sum(get(severity_col) == "Catastrophic"),
    n_stocks_in_month = .N
  ), by = .(Event, Event_Date, band, month_type)]
  
  result[, Pass_pct := (Pass / n_stocks_in_month) * 100]
  result[, n_stocks_in_month := NULL]
  
  # Reorder columns to match v4.2
  setcolorder(result, c("Event", "Event_Date", "band", "month_type", "Pass", "Pass_pct",
                        "Total_fail", "Marginal", "Moderate", "Severe", "Catastrophic"))
  result
}

baseline_total <- aggregate_eval(eval_base, "passed_baseline_total", "severity_baseline_total")
baseline_consecutive <- aggregate_eval(eval_base, "passed_baseline_consecutive", "severity_baseline_consecutive")
universal_total <- aggregate_eval(eval_base, "passed_universal_total", "severity_universal_total")
universal_consecutive <- aggregate_eval(eval_base, "passed_universal_consecutive", "severity_universal_consecutive")

cat("  Evaluation tables created.\n\n")

# ==============================================================================
# 5. RUN BINOMIAL TESTS
# ==============================================================================

cat("Step 5: Running binomial significance tests...\n")

# EXACT from v4.2: binom.test(Pass, n_stocks, p = 0.50, alternative = "greater")
add_binomial_tests <- function(dt) {
  dt[, binomial_p_value := mapply(function(k) {
    binom.test(k, n_stocks, p = 0.50, alternative = "greater")$p.value
  }, Pass)]
  dt[, binomial_significant := binomial_p_value < 0.05]
  dt
}

baseline_total <- add_binomial_tests(baseline_total)
baseline_consecutive <- add_binomial_tests(baseline_consecutive)
universal_total <- add_binomial_tests(universal_total)
universal_consecutive <- add_binomial_tests(universal_consecutive)

cat("  Binomial tests completed.\n\n")

# ==============================================================================
# 6. EXPORT DETAIL TABLES
# ==============================================================================

cat("Step 6: Exporting detail tables...\n")

export_by_band <- function(dt, table_name) {
  for (band_val in c(85, 90, 95)) {
    band_dt <- dt[band == band_val]
    filename <- sprintf("%s_%s_%d.csv", OUTPUT_PREFIX, table_name, band_val)
    fwrite(band_dt, file.path(OUTPUT_DIR, filename))
    cat(sprintf("  ✓ %s (%d rows)\n", filename, nrow(band_dt)))
  }
}

export_by_band(baseline_total, "TABLE1_Baseline_Total")
export_by_band(baseline_consecutive, "TABLE2_Baseline_Consecutive")
export_by_band(universal_total, "TABLE3_Universal_Total")
export_by_band(universal_consecutive, "TABLE4_Universal_Consecutive")

cat("\n")

# ==============================================================================
# 7. CREATE EVENT SUMMARY TABLES
# ==============================================================================

cat("Step 7: Creating event summary tables...\n")

create_event_summary <- function(total_dt, consec_dt, summary_type) {
  
  format_pval <- function(p) {
    fifelse(p < 0.001, sprintf("%.2e", p), sprintf("%.3f", p))
  }
  
  # Filter to Event + Recovery rows only
  total_event <- total_dt[month_type %in% c("Event", "Recovery1", "Recovery2")]
  consec_event <- consec_dt[month_type %in% c("Event", "Recovery1", "Recovery2")]
  
  # Pivot to wide format
  total_wide <- dcast(total_event, Event + Event_Date + month_type ~ band, value.var = "Pass_pct")
  setnames(total_wide, c("85", "90", "95"), c("Total_85", "Total_90", "Total_95"))
  
  consec_wide <- dcast(consec_event, Event + Event_Date + month_type ~ band, value.var = "Pass_pct")
  setnames(consec_wide, c("85", "90", "95"), c("Consec_85", "Consec_90", "Consec_95"))
  
  # Get p-values from 90% band (EXACT from v4.2)
  pvals_total <- total_event[band == 90, .(Event, month_type, p_Total = binomial_p_value)]
  pvals_consec <- consec_event[band == 90, .(Event, month_type, p_Consec = binomial_p_value)]
  
  # Merge
  result <- merge(total_wide, consec_wide, by = c("Event", "Event_Date", "month_type"))
  result <- merge(result, pvals_total, by = c("Event", "month_type"))
  result <- merge(result, pvals_consec, by = c("Event", "month_type"))
  
  # Format p-values
  result[, p_Total := format_pval(p_Total)]
  result[, p_Consec := format_pval(p_Consec)]
  
  # Round percentages
  pct_cols <- c("Total_85", "Total_90", "Total_95", "Consec_85", "Consec_90", "Consec_95")
  result[, (pct_cols) := lapply(.SD, round, 1), .SDcols = pct_cols]
  
  # Create display Event name (COVID with period) - EXACT from v4.2
  result[, Event_Display := fifelse(
    Event == "COVID",
    paste0("COVID (", month_type, ")"),
    Event
  )]
  result[Event == "COVID" & month_type == "Event", Event_Date := "Mar 2020"]
  result[Event == "COVID" & month_type == "Recovery1", Event_Date := "Apr 2020"]
  result[Event == "COVID" & month_type == "Recovery2", Event_Date := "May 2020"]
  
  # Order - EXACT from v4.2
  event_order <- c("Subprime", "BearStearns", "Lehman", "March2009", "FlashCrash",
                   "DebtDowngrade", "EuroDebt", "China", "Brexit", "Volmageddon",
                   "COVID (Event)", "COVID (Recovery1)", "COVID (Recovery2)",
                   "Russia", "SVB", "YenCarry")
  
  result[, Event_Display := factor(Event_Display, levels = event_order)]
  setorder(result, Event_Display)
  
  # Final columns
  result <- result[, .(Event = Event_Display, Date = Event_Date,
                       Total_85, Total_90, Total_95,
                       Consec_85, Consec_90, Consec_95,
                       p_Total, p_Consec)]
  
  # Calculate TOTAL/AVG row - EXACT from v4.2 (exclude Recovery rows)
  event_rows <- result[!grepl("Recovery", Event)]
  
  sig_total <- sum(as.numeric(event_rows$p_Total) < 0.05, na.rm = TRUE)
  sig_consec <- sum(as.numeric(event_rows$p_Consec) < 0.05, na.rm = TRUE)
  
  total_row <- data.table(
    Event = "TOTAL/AVG",
    Date = "14 events",
    Total_85 = round(mean(event_rows$Total_85, na.rm = TRUE), 1),
    Total_90 = round(mean(event_rows$Total_90, na.rm = TRUE), 1),
    Total_95 = round(mean(event_rows$Total_95, na.rm = TRUE), 1),
    Consec_85 = round(mean(event_rows$Consec_85, na.rm = TRUE), 1),
    Consec_90 = round(mean(event_rows$Consec_90, na.rm = TRUE), 1),
    Consec_95 = round(mean(event_rows$Consec_95, na.rm = TRUE), 1),
    p_Total = sprintf("%d/14 sig", sig_total),
    p_Consec = sprintf("%d/14 sig", sig_consec)
  )
  
  rbindlist(list(result, total_row))
}

cat("  Creating Baseline event summary...\n")
baseline_event_summary <- create_event_summary(baseline_total, baseline_consecutive, "Baseline")
baseline_summary_file <- sprintf("%s_EVENT_SUMMARY_Baseline.csv", OUTPUT_PREFIX)
fwrite(baseline_event_summary, file.path(OUTPUT_DIR, baseline_summary_file))
cat(sprintf("  ✓ %s (%d rows)\n", baseline_summary_file, nrow(baseline_event_summary)))

cat("  Creating Universal event summary...\n")
universal_event_summary <- create_event_summary(universal_total, universal_consecutive, "Universal")
universal_summary_file <- sprintf("%s_EVENT_SUMMARY_Universal.csv", OUTPUT_PREFIX)
fwrite(universal_event_summary, file.path(OUTPUT_DIR, universal_summary_file))
cat(sprintf("  ✓ %s (%d rows)\n", universal_summary_file, nrow(universal_event_summary)))

cat("\n")

# ==============================================================================
# 8. CREATE STATISTICAL SUMMARY
# ==============================================================================

cat("Step 8: Creating statistical summary...\n")

create_summary <- function(dt, table_name) {
  dt[, .(
    Table = table_name,
    Total_Rows = .N,
    Total_Event_Rows = sum(month_type == "Event"),
    Significant_Events = sum(month_type == "Event" & binomial_significant == TRUE),
    Pct_Significant = round(sum(month_type == "Event" & binomial_significant == TRUE) / 
                             sum(month_type == "Event") * 100, 1),
    Avg_Pass_Rate_All = round(mean(Pass_pct, na.rm = TRUE), 1),
    Avg_Pass_Rate_Event = round(mean(Pass_pct[month_type == "Event"], na.rm = TRUE), 1)
  ), by = band][, .(Table, band, Total_Rows, Total_Event_Rows, Significant_Events,
                     Pct_Significant, Avg_Pass_Rate_All, Avg_Pass_Rate_Event)]
}

statistical_summary <- rbindlist(list(
  create_summary(baseline_total, "TABLE1_Baseline_Total"),
  create_summary(baseline_consecutive, "TABLE2_Baseline_Consecutive"),
  create_summary(universal_total, "TABLE3_Universal_Total"),
  create_summary(universal_consecutive, "TABLE4_Universal_Consecutive")
))

summary_filename <- sprintf("%s_STATISTICAL_SUMMARY.csv", OUTPUT_PREFIX)
fwrite(statistical_summary, file.path(OUTPUT_DIR, summary_filename))
cat(sprintf("  ✓ %s\n\n", summary_filename))

# ==============================================================================
# FINAL SUMMARY
# ==============================================================================

cat("==============================================================================\n")
cat("SHOCK VALIDATION COMPLETE (14 EVENTS)\n")
cat("==============================================================================\n\n")

cat("EVENTS ANALYZED:\n")
cat("  2005-2014: Subprime, BearStearns, Lehman, March2009, FlashCrash,\n")
cat("             DebtDowngrade, EuroDebt\n")
cat("  2015-2024: China, Brexit, Volmageddon, COVID, Russia, SVB, YenCarry\n\n")

cat(sprintf("OUTPUT: %s/\n", OUTPUT_DIR))
cat("  • 2 Event Summary Tables (Baseline, Universal)\n")
cat("  • 12 Detail Tables (4 methods × 3 bands)\n")
cat("  • 1 Statistical Summary\n\n")

cat("==============================================================================\n")
