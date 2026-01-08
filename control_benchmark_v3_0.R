################################################################################
# BENCHMARK BACKTEST - EVENT-DRIVEN (ACADEMIC STANDARD)
# File: control_benchmark_v3_0.R
# Version: 3.0
# Date: 2025-01-08
#
# VERSION HISTORY:
#   v3.0  - STUDY COMPLIANCE: Updated periods to 2006-2025 with labels
#           (GFC-Era, Post-GFC, FULL)
#         - ADDED: return_per_exposure metric (excess_return / avg_exposure)
#         - PLACEHOLDER: INPUT_FILE for benchmark prices
#   v2.4  - FIXED: Equity curve - only include exit cash flows for exits WITHIN period
#   v2.2  - FIXED: Equity curve - explicit closed/open split (exclude exit_idx for closed only)
#   v2.0  - FIXED: Equity curve NA handling for trades without exits
#           - Line 739: exec_dt[is.na(exit_idx), exit_idx := n_dates]
#           - Line 790: exit_events filtered to !is.na(exit_price)
#   v1.18 - Native exits NO forced exit (wait forever for signal)
#           Only patience and random_exit have 180-day MAX_HOLD_DAYS
#   v1.16 - v1.14 pre-compute + v1.15 vectorized equity curve
#   v1.15 - BURNED (started from v1.10)
#   v1.14 - Pre-compute trades structure (528 → 44 compute calls)
#   v1.13 - BURNED (fucked up patience thresholds)
#
# ACADEMIC STANDARD COMPLIANCE:
#   All 22 native benchmarks use academically-correct entry AND exit signals.
#   All 22 patience benchmarks use same academic entries with TSF gradient exit.
#
# EXIT SIGNAL STANDARDS (NATIVE):
#   - ROC: Zero-line crossover (roc > 0 AND roc_prev <= 0)
#   - MA_CROSS: Death cross crossover (ma50 < ma200 AND ma50_prev >= ma200_prev)
#   - MACD: Bearish crossover (macd < signal AND macd_prev >= signal_prev)
#   - RSI: Threshold (rsi > 70)
#   - Bollinger: Threshold (value > bb_upper)
#   - Donchian: Threshold (value == donchian_high)
#   - Mean reversion: Recovery thresholds
#   - Calendar: Time-based holds
#
# ARCHITECTURE:
#   Phase 1: Vectorized signal detection (data.table)
#   Phase 2: Vectorized exit computation per entry
#   Phase 3: Event queue processing (events only)
#   Phase 4: Vectorized equity curve construction
#
# POSITION SIZES: 5%, 10%, 15%, 20%
# STRATEGIES: 44 total (32 signal + 12 calendar)
################################################################################

suppressPackageStartupMessages({
  library(data.table)
  library(zoo)
  library(openxlsx)
})

set.seed(42)

cat("================================================================================\n")
cat("BENCHMARK BACKTEST - EVENT-DRIVEN v3.0 (JBEF STUDY COMPLIANCE)\n")
cat("================================================================================\n\n")

# ==============================================================================
# CONFIGURATION
# ==============================================================================

INPUT_FILE <- "PLACEHOLDER_BENCHMARK_PRICES.csv"  # TODO: Specify benchmark prices file

INITIAL_CAPITAL <- 100000
TRANSACTION_COST_PCT <- 0.001
RISK_FREE_RATE <- 0.04
NET_MULTIPLIER <- (1 - TRANSACTION_COST_PCT)^2
MAX_HOLD_DAYS <- 180

# Technical parameters (CANONICAL)
BOLLINGER_PERIOD <- 20
BOLLINGER_SD <- 2
RSI_PERIOD <- 14
RSI_OVERSOLD <- 30
MA_SHORT <- 50
MA_LONG <- 200
MACD_FAST <- 12
MACD_SLOW <- 26
MACD_SIGNAL <- 9
DONCHIAN_PERIOD <- 20
ROC_PERIOD <- 10
ROC_THRESHOLD <- -0.05
DIP_SMALL <- 0.05
DIP_LARGE <- 0.10
SD_PERIOD <- 20

# Random probabilities
RANDOM_TSF_PROB <- 0.025
RANDOM_UNIFORM_PROB <- 0.01

# Patience gradient
PATIENCE_DAYS <- c(60, 90, 120, 180)
PATIENCE_TARGETS <- c(0.15, 0.10, 0.05, 0.02)

get_patience_target <- function(days_held) {
  if (days_held < 60) return(0.15)
  if (days_held < 90) return(0.10)
  if (days_held < 120) return(0.05)
  if (days_held < 180) return(0.02)
  return(0.00)
}

# ==============================================================================
# POSITION SIZES
# ==============================================================================

POSITION_SIZES <- list(
  list(name = "p05", pct = 0.05),
  list(name = "p10", pct = 0.10),
  list(name = "p15", pct = 0.15),
  list(name = "p20", pct = 0.20)
)

# ==============================================================================
# TIME PERIODS (Updated for JBEF Study: 2006-2025)
# ==============================================================================

PERIODS <- list(
  list(name = "2006-2015", label = "GFC-Era",  start = as.Date("2006-01-01"), end = as.Date("2015-12-31")),
  list(name = "2016-2025", label = "Post-GFC", start = as.Date("2016-01-01"), end = as.Date("2025-12-31")),
  list(name = "2006-2025", label = "FULL",     start = as.Date("2006-01-01"), end = as.Date("2025-12-31"))
)

# ==============================================================================
# STRATEGIES (44 total: 32 signal + 12 calendar)
# ==============================================================================

STRATEGIES <- list(
  # SIGNAL - TECHNICAL NATIVE
  list(name = "bollinger_native", entry = "entry_bollinger", exit = "bollinger", refit = "signal", exit_strategy = "native"),
  list(name = "rsi_native", entry = "entry_rsi", exit = "rsi", refit = "signal", exit_strategy = "native"),
  list(name = "ma_cross_native", entry = "entry_ma_cross", exit = "ma_cross", refit = "signal", exit_strategy = "native"),
  list(name = "macd_native", entry = "entry_macd", exit = "macd", refit = "signal", exit_strategy = "native"),
  list(name = "donchian_native", entry = "entry_donchian", exit = "donchian", refit = "signal", exit_strategy = "native"),
  list(name = "roc_native", entry = "entry_roc", exit = "roc", refit = "signal", exit_strategy = "native"),
  # SIGNAL - TECHNICAL PATIENCE
  list(name = "bollinger_patience", entry = "entry_bollinger", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "rsi_patience", entry = "entry_rsi", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "ma_cross_patience", entry = "entry_ma_cross", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "macd_patience", entry = "entry_macd", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "donchian_patience", entry = "entry_donchian", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "roc_patience", entry = "entry_roc", exit = "patience", refit = "signal", exit_strategy = "patience"),
  # SIGNAL - MEAN REVERSION NATIVE
  list(name = "dip_5_native", entry = "entry_dip_5", exit = "dip_recover", refit = "signal", exit_strategy = "native"),
  list(name = "dip_10_native", entry = "entry_dip_10", exit = "dip_recover", refit = "signal", exit_strategy = "native"),
  list(name = "sd_2_native", entry = "entry_sd_2", exit = "sd_recover", refit = "signal", exit_strategy = "native"),
  list(name = "sd_3_native", entry = "entry_sd_3", exit = "sd_recover", refit = "signal", exit_strategy = "native"),
  list(name = "down_3_native", entry = "entry_down_3", exit = "down_recover", refit = "signal", exit_strategy = "native"),
  list(name = "down_5_native", entry = "entry_down_5", exit = "down_recover", refit = "signal", exit_strategy = "native"),
  # SIGNAL - MEAN REVERSION PATIENCE
  list(name = "dip_5_patience", entry = "entry_dip_5", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "dip_10_patience", entry = "entry_dip_10", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "sd_2_patience", entry = "entry_sd_2", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "sd_3_patience", entry = "entry_sd_3", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "down_3_patience", entry = "entry_down_3", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "down_5_patience", entry = "entry_down_5", exit = "patience", refit = "signal", exit_strategy = "patience"),
  # SIGNAL - CONTRARIAN NATIVE
  list(name = "52w_low_native", entry = "entry_52w_low", exit = "pct_target_10", refit = "signal", exit_strategy = "native"),
  list(name = "52w_high_native", entry = "entry_52w_high", exit = "pct_target_10", refit = "signal", exit_strategy = "native"),
  # SIGNAL - CONTRARIAN PATIENCE
  list(name = "52w_low_patience", entry = "entry_52w_low", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "52w_high_patience", entry = "entry_52w_high", exit = "patience", refit = "signal", exit_strategy = "patience"),
  # SIGNAL - TREND NATIVE
  list(name = "below_ma_native", entry = "entry_below_ma", exit = "pct_target_5", refit = "signal", exit_strategy = "native"),
  list(name = "above_ma_native", entry = "entry_above_ma", exit = "pct_target_5", refit = "signal", exit_strategy = "native"),
  # SIGNAL - TREND PATIENCE
  list(name = "below_ma_patience", entry = "entry_below_ma", exit = "patience", refit = "signal", exit_strategy = "patience"),
  list(name = "above_ma_patience", entry = "entry_above_ma", exit = "patience", refit = "signal", exit_strategy = "patience"),
  # CALENDAR - NATIVE
  list(name = "monday_native", entry = "entry_monday", exit = "hold_5", refit = "calendar", exit_strategy = "native"),
  list(name = "first_month_native", entry = "entry_first_month", exit = "hold_5", refit = "calendar", exit_strategy = "native"),
  list(name = "january_native", entry = "entry_january", exit = "hold_5", refit = "calendar", exit_strategy = "native"),
  list(name = "november_native", entry = "entry_november", exit = "hold_5", refit = "calendar", exit_strategy = "native"),
  # CALENDAR - PATIENCE
  list(name = "monday_patience", entry = "entry_monday", exit = "patience", refit = "calendar", exit_strategy = "patience"),
  list(name = "first_month_patience", entry = "entry_first_month", exit = "patience", refit = "calendar", exit_strategy = "patience"),
  list(name = "january_patience", entry = "entry_january", exit = "patience", refit = "calendar", exit_strategy = "patience"),
  list(name = "november_patience", entry = "entry_november", exit = "patience", refit = "calendar", exit_strategy = "patience"),
  # CALENDAR - RANDOM NATIVE
  list(name = "random_tsf_native", entry = "entry_random_tsf", exit = "random_exit", refit = "calendar", exit_strategy = "native"),
  list(name = "random_uniform_native", entry = "entry_random_uniform", exit = "random_exit", refit = "calendar", exit_strategy = "native"),
  # CALENDAR - RANDOM PATIENCE
  list(name = "random_tsf_patience", entry = "entry_random_tsf", exit = "patience", refit = "calendar", exit_strategy = "patience"),
  list(name = "random_uniform_patience", entry = "entry_random_uniform", exit = "patience", refit = "calendar", exit_strategy = "patience")
)

# ==============================================================================
# METRIC FUNCTIONS
# ==============================================================================

calc_sharpe <- function(equity_vec) {
  if (length(equity_vec) < 10) return(NA_real_)
  rets <- diff(equity_vec) / head(equity_vec, -1)
  rets <- rets[is.finite(rets)]
  if (length(rets) < 10 || sd(rets) == 0) return(NA_real_)
  (mean(rets) * 252 - RISK_FREE_RATE) / (sd(rets) * sqrt(252))
}

calc_sortino <- function(equity_vec) {
  if (length(equity_vec) < 10) return(NA_real_)
  rets <- diff(equity_vec) / head(equity_vec, -1)
  rets <- rets[is.finite(rets)]
  if (length(rets) < 10) return(NA_real_)
  daily_rf <- RISK_FREE_RATE / 252
  excess_rets <- rets - daily_rf
  downside_rets <- pmin(excess_rets, 0)
  downside_dev <- sqrt(mean(downside_rets^2)) * sqrt(252)
  if (downside_dev <= 0) return(NA_real_)
  (mean(rets) * 252 - RISK_FREE_RATE) / downside_dev
}

calc_calmar <- function(equity_vec, n_years) {
  if (length(equity_vec) < 10 || n_years <= 0) return(NA_real_)
  total_ret <- tail(equity_vec, 1) / head(equity_vec, 1) - 1
  cagr <- (1 + total_ret)^(1/n_years) - 1
  max_dd <- calc_max_drawdown(equity_vec)
  if (is.na(max_dd) || abs(max_dd) < 0.001) return(NA_real_)
  cagr / abs(max_dd)
}

calc_volatility <- function(equity_vec) {
  if (length(equity_vec) < 10) return(NA_real_)
  rets <- diff(equity_vec) / head(equity_vec, -1)
  rets <- rets[is.finite(rets)]
  if (length(rets) < 10) return(NA_real_)
  sd(rets) * sqrt(252)
}

calc_skewness <- function(equity_vec) {
  if (length(equity_vec) < 10) return(NA_real_)
  rets <- diff(equity_vec) / head(equity_vec, -1)
  rets <- rets[is.finite(rets)]
  n <- length(rets)
  if (n < 10) return(NA_real_)
  m <- mean(rets); s <- sd(rets)
  if (s <= 0) return(NA_real_)
  (n / ((n-1) * (n-2))) * sum(((rets - m) / s)^3)
}

calc_kurtosis <- function(equity_vec) {
  if (length(equity_vec) < 10) return(NA_real_)
  rets <- diff(equity_vec) / head(equity_vec, -1)
  rets <- rets[is.finite(rets)]
  n <- length(rets)
  if (n < 10) return(NA_real_)
  m <- mean(rets); s <- sd(rets)
  if (s <= 0) return(NA_real_)
  ((n * (n+1)) / ((n-1) * (n-2) * (n-3))) * sum(((rets - m) / s)^4) - 
    (3 * (n-1)^2) / ((n-2) * (n-3))
}

calc_max_drawdown <- function(equity_vec) {
  if (length(equity_vec) < 2) return(NA_real_)
  running_max <- cummax(equity_vec)
  drawdowns <- (equity_vec - running_max) / running_max
  min(drawdowns, na.rm = TRUE)
}

calc_avg_exposure <- function(cash_vec, equity_vec) {
  if (length(cash_vec) != length(equity_vec)) return(NA_real_)
  invested <- equity_vec - cash_vec
  mean(invested / equity_vec, na.rm = TRUE)
}

# ==============================================================================
# CALCULATE INDICATORS (CANONICAL)
# ==============================================================================

calculate_indicators <- function(dt) {
  cat("Calculating indicators...\n")
  
  setorder(dt, forecast_id, date)
  
  dt[, `:=`(
    # Bollinger
    bb_sma = rollmean(value, BOLLINGER_PERIOD, fill = NA, align = "right"),
    bb_sd = rollapply(value, BOLLINGER_PERIOD, sd, fill = NA, align = "right"),
    
    # RSI components
    price_change = value - shift(value),
    
    # Moving averages
    ma_short = rollmean(value, MA_SHORT, fill = NA, align = "right"),
    ma_long = rollmean(value, MA_LONG, fill = NA, align = "right"),
    
    # Donchian
    donchian_high = rollapply(value, DONCHIAN_PERIOD, max, fill = NA, align = "right"),
    donchian_low = rollapply(value, DONCHIAN_PERIOD, min, fill = NA, align = "right"),
    
    # ROC
    roc = (value - shift(value, ROC_PERIOD)) / shift(value, ROC_PERIOD),
    
    # Mean reversion
    high_20d = rollapply(value, SD_PERIOD, max, fill = NA, align = "right"),
    mean_20d = rollmean(value, SD_PERIOD, fill = NA, align = "right"),
    sd_20d = rollapply(value, SD_PERIOD, sd, fill = NA, align = "right"),
    
    # 52-week
    high_52w = rollapply(value, 252, max, fill = NA, align = "right"),
    low_52w = rollapply(value, 252, min, fill = NA, align = "right")
  ), by = forecast_id]
  
  # Derived
  dt[, `:=`(
    bb_lower = bb_sma - (BOLLINGER_SD * bb_sd),
    bb_upper = bb_sma + (BOLLINGER_SD * bb_sd),
    pct_from_high = (value - high_20d) / high_20d,
    z_score = (value - mean_20d) / sd_20d,
    gain = fifelse(price_change > 0, price_change, 0),
    loss = fifelse(price_change < 0, abs(price_change), 0),
    down_day = value < shift(value)
  ), by = forecast_id]
  
  # RSI
  dt[, `:=`(
    avg_gain = rollapply(gain, RSI_PERIOD, mean, fill = NA, align = "right"),
    avg_loss = rollapply(loss, RSI_PERIOD, mean, fill = NA, align = "right")
  ), by = forecast_id]
  
  dt[, rs := fifelse(avg_loss == 0, 100, avg_gain / avg_loss)]
  dt[, rsi := 100 - (100 / (1 + rs))]
  
  # MACD
  dt[, `:=`(
    ema_fast = rollmean(value, MACD_FAST, fill = NA, align = "right"),
    ema_slow = rollmean(value, MACD_SLOW, fill = NA, align = "right")
  ), by = forecast_id]
  dt[, macd_line := ema_fast - ema_slow]
  dt[, macd_signal := rollmean(macd_line, MACD_SIGNAL, fill = NA, align = "right"), by = forecast_id]
  
  # Consecutive down days
  dt[, consec_down := {
    result <- numeric(.N)
    count <- 0
    for (i in seq_len(.N)) {
      if (is.na(down_day[i])) { count <- 0 }
      else if (down_day[i]) { count <- count + 1 }
      else { count <- 0 }
      result[i] <- count
    }
    result
  }, by = forecast_id]
  
  cat("Indicators done.\n")
  return(dt)
}

# ==============================================================================
# GENERATE ENTRY SIGNALS (CANONICAL - EXACT COPY)
# ==============================================================================

generate_signals <- function(dt) {
  cat("Generating entry signals...\n")
  
  setorder(dt, forecast_id, date)
  
  # Calendar columns
  dt[, day_of_week := weekdays(date)]
  dt[, month := as.integer(format(date, "%m"))]
  dt[, first_of_month := date == min(date), by = .(forecast_id, format(date, "%Y-%m"))]
  
  # SIGNAL ENTRIES (CANONICAL - crossover logic)
  dt[, `:=`(
    # Technical
    entry_bollinger = (value < bb_lower) & (shift(value) >= shift(bb_lower)),
    entry_rsi = (rsi < RSI_OVERSOLD) & (shift(rsi) >= RSI_OVERSOLD),
    entry_ma_cross = (ma_short > ma_long) & (shift(ma_short) <= shift(ma_long)),
    entry_macd = (macd_line > macd_signal) & (shift(macd_line) <= shift(macd_signal)),
    entry_donchian = (value == donchian_low) & (shift(value) != shift(donchian_low)),
    entry_roc = (roc < ROC_THRESHOLD) & (shift(roc) >= ROC_THRESHOLD),
    
    # Mean reversion
    entry_dip_5 = (pct_from_high < -DIP_SMALL) & (shift(pct_from_high) >= -DIP_SMALL),
    entry_dip_10 = (pct_from_high < -DIP_LARGE) & (shift(pct_from_high) >= -DIP_LARGE),
    entry_sd_2 = (z_score < -2) & (shift(z_score) >= -2),
    entry_sd_3 = (z_score < -3) & (shift(z_score) >= -3),
    entry_down_3 = (consec_down >= 3) & (shift(consec_down) < 3),
    entry_down_5 = (consec_down >= 5) & (shift(consec_down) < 5),
    
    # Contrarian/Momentum
    entry_52w_low = (value == low_52w) & (shift(value) != shift(low_52w)),
    entry_52w_high = (value == high_52w) & (shift(value) != shift(high_52w)),
    
    # Trend
    entry_below_ma = (value < ma_long) & (shift(value) >= shift(ma_long)),
    entry_above_ma = (value > ma_long) & (shift(value) <= shift(ma_long))
  ), by = forecast_id]
  
  # CALENDAR ENTRIES (CANONICAL)
  dt[, `:=`(
    entry_monday = (day_of_week == "Monday"),
    entry_first_month = first_of_month,
    entry_january = (month == 1) & (shift(month) != 1 | is.na(shift(month))),
    entry_november = (month == 11) & (shift(month) != 11 | is.na(shift(month))),
    entry_random_tsf = runif(.N) < RANDOM_TSF_PROB,
    entry_random_uniform = runif(.N) < RANDOM_UNIFORM_PROB
  ), by = forecast_id]
  
  # Replace NA with FALSE
  entry_cols <- grep("^entry_", names(dt), value = TRUE)
  for (col in entry_cols) {
    dt[is.na(get(col)), (col) := FALSE]
  }
  
  cat("Signals done.\n")
  return(dt)
}

# ==============================================================================
# COMPUTE POTENTIAL TRADES (EVENT-DRIVEN)
# ==============================================================================

compute_potential_trades <- function(dt, entry_col, exit_type) {
  entries <- dt[get(entry_col) == TRUE & !is.na(value),
                .(forecast_id, entry_date = date, entry_price = value)]
  
  if (nrow(entries) == 0) return(data.table())
  
  setkey(dt, forecast_id, date)
  entries[, entry_id := .I]
  
  results <- entries[, {
    fid <- forecast_id
    e_date <- entry_date
    e_price <- entry_price
    
    future <- dt[forecast_id == fid & date > e_date]
    
    if (nrow(future) == 0) {
      list(exit_date = as.Date(NA), exit_price = NA_real_,
           days_held = NA_integer_, gross_return = NA_real_,
           exit_reason = NA_character_, forced_exit = NA)
    } else {
      future[, days_held := as.integer(as.numeric(date - e_date))]
      future[, pos_return := (value - e_price) / e_price]
      
      exit_idx <- NA_integer_
      exit_reason <- NA_character_
      forced <- FALSE
      
      # VECTORIZED EXIT LOGIC BY TYPE
      # NATIVE EXITS: Wait forever for signal, NO forced exit
      # PATIENCE ONLY: Has 180-day max hold
      
      if (exit_type == "bollinger") {
        signal_idx <- which(!is.na(future$bb_upper) & future$value > future$bb_upper)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "bb_upper"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "rsi") {
        signal_idx <- which(!is.na(future$rsi) & future$rsi > 70)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "rsi_overbought"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "ma_cross") {
        # Death cross: MA short crosses below MA long
        prev_ma_short <- c(NA_real_, head(future$ma_short, -1))
        prev_ma_long <- c(NA_real_, head(future$ma_long, -1))
        signal_idx <- which(!is.na(future$ma_short) & !is.na(future$ma_long) &
                             !is.na(prev_ma_short) & !is.na(prev_ma_long) &
                             future$ma_short < future$ma_long & 
                             prev_ma_short >= prev_ma_long)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "death_cross"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "macd") {
        # MACD bearish crossover: MACD line crosses below signal line
        prev_macd_line <- c(NA_real_, head(future$macd_line, -1))
        prev_macd_signal <- c(NA_real_, head(future$macd_signal, -1))
        signal_idx <- which(!is.na(future$macd_line) & !is.na(future$macd_signal) &
                             !is.na(prev_macd_line) & !is.na(prev_macd_signal) &
                             future$macd_line < future$macd_signal &
                             prev_macd_line >= prev_macd_signal)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "macd_bearish"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "donchian") {
        signal_idx <- which(!is.na(future$donchian_high) & future$value == future$donchian_high)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "donchian_high"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "roc") {
        # Zero-line crossover: ROC crosses above 0
        prev_roc <- c(NA_real_, head(future$roc, -1))
        signal_idx <- which(!is.na(future$roc) & !is.na(prev_roc) &
                             future$roc > 0 & prev_roc <= 0)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "roc_zero_cross"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "dip_recover") {
        signal_idx <- which(!is.na(future$pct_from_high) & future$pct_from_high >= 0)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "recovered"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "sd_recover") {
        signal_idx <- which(!is.na(future$z_score) & future$z_score >= 0)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "z_normalized"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "down_recover") {
        signal_idx <- which(!is.na(future$down_day) & !future$down_day)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "up_day"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "pct_target_10") {
        signal_idx <- which(future$pos_return >= 0.10)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "10pct_gain"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "pct_target_5") {
        signal_idx <- which(future$pos_return >= 0.05)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "5pct_gain"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "hold_5") {
        signal_idx <- which(future$days_held >= 5)[1]
        if (!is.na(signal_idx)) {
          exit_idx <- signal_idx; exit_reason <- "5day_hold"
        }
        # No signal = no exit (position stays open)
        
      } else if (exit_type == "random_exit") {
        # Random exit has 180-day max hold
        for (j in seq_len(nrow(future))) {
          if (future$days_held[j] >= MAX_HOLD_DAYS) {
            exit_idx <- j; exit_reason <- "hard_exit"; forced <- TRUE; break
          }
          if (runif(1) < 0.05) {
            exit_idx <- j; exit_reason <- "random_exit"; break
          }
        }
        
      } else if (exit_type == "patience") {
        # Patience has 180-day max hold
        hard_idx <- which(future$days_held >= MAX_HOLD_DAYS)[1]
        
        # Vectorized patience thresholds (EXACT match to get_patience_target)
        threshold <- fifelse(future$days_held < 60, 0.15,
                      fifelse(future$days_held < 90, 0.10,
                      fifelse(future$days_held < 120, 0.05,
                      fifelse(future$days_held < 180, 0.02, 0.00))))
        signal_idx <- which(future$pos_return >= threshold)[1]
        
        if (is.na(signal_idx) && is.na(hard_idx)) {
          # No exit
        } else if (is.na(signal_idx)) {
          exit_idx <- hard_idx; exit_reason <- "hard_exit"; forced <- TRUE
        } else if (is.na(hard_idx) || signal_idx < hard_idx) {
          exit_idx <- signal_idx
          thr <- threshold[signal_idx]
          exit_reason <- sprintf("profit_%.0f%%", thr * 100)
        } else {
          exit_idx <- hard_idx; exit_reason <- "hard_exit"; forced <- TRUE
        }
      }
      
      if (is.na(exit_idx)) {
        list(exit_date = as.Date(NA), exit_price = NA_real_,
             days_held = NA_integer_, gross_return = NA_real_,
             exit_reason = NA_character_, forced_exit = NA)
      } else {
        exit_row <- future[exit_idx]
        list(exit_date = exit_row$date, exit_price = exit_row$value,
             days_held = exit_row$days_held, gross_return = exit_row$pos_return,
             exit_reason = exit_reason, forced_exit = forced)
      }
    }
  }, by = .(entry_id, forecast_id, entry_date, entry_price)]
  
  results[, entry_id := NULL]
  results
}

# ==============================================================================
# APPLY CASH CONSTRAINTS (EVENT-DRIVEN)
# ==============================================================================

apply_cash_constraints_event <- function(trades, all_dates, dt, position_pct, price_matrix = NULL) {
  n_dates <- length(all_dates)
  
  trades <- trades[!is.na(entry_price)]
  if (nrow(trades) == 0) {
    return(list(
      realized = data.table(),
      equity_gross = rep(INITIAL_CAPITAL, n_dates),
      equity_net = rep(INITIAL_CAPITAL, n_dates),
      cash_gross = rep(INITIAL_CAPITAL, n_dates),
      cash_net = rep(INITIAL_CAPITAL, n_dates)
    ))
  }
  
  trades[, trade_id := .I]
  entries <- trades[, .(date = entry_date, type = "entry", forecast_id, price = entry_price, trade_id)]
  
  trades_with_exit <- trades[!is.na(exit_price)]
  if (nrow(trades_with_exit) > 0) {
    exits <- trades_with_exit[, .(date = exit_date, type = "exit", forecast_id, price = exit_price, trade_id,
                                   days_held, gross_return, exit_reason, forced_exit)]
  } else {
    exits <- data.table(date = as.Date(character(0)), type = character(0), forecast_id = character(0),
                        price = numeric(0), trade_id = integer(0), days_held = integer(0),
                        gross_return = numeric(0), exit_reason = character(0), forced_exit = logical(0))
  }
  
  events <- rbindlist(list(entries, exits), fill = TRUE)
  events[type == "exit", type_order := 1]
  events[type == "entry", type_order := 2]
  setorder(events, date, type_order, forecast_id)
  
  gross_cash <- INITIAL_CAPITAL
  net_cash <- INITIAL_CAPITAL
  
  open_positions <- list()
  realized_list <- vector("list", nrow(trades))
  realized_count <- 0
  executed <- logical(nrow(trades))
  
  # Track executed trades with shares for vectorized equity curve
  exec_info <- vector("list", nrow(trades))
  exec_count <- 0
  
  for (i in seq_len(nrow(events))) {
    ev <- events[i]
    
    if (ev$type == "exit") {
      pos_key <- as.character(ev$trade_id)
      if (!is.null(open_positions[[pos_key]])) {
        pos <- open_positions[[pos_key]]
        
        if (!is.na(ev$price)) {
          gross_proceeds <- pos$shares_gross * ev$price
          net_proceeds <- pos$shares_net * ev$price * (1 - TRANSACTION_COST_PCT)
          
          gross_cash <- gross_cash + gross_proceeds
          net_cash <- net_cash + net_proceeds
          
          net_return <- NET_MULTIPLIER * (1 + ev$gross_return) - 1
          
          realized_count <- realized_count + 1
          realized_list[[realized_count]] <- data.table(
            forecast_id = ev$forecast_id,
            entry_date = pos$entry_date,
            exit_date = ev$date,
            entry_price = pos$entry_price,
            exit_price = ev$price,
            gross_return = ev$gross_return,
            net_return = net_return,
            duration_days = ev$days_held,
            exit_reason = ev$exit_reason,
            forced_exit = ev$forced_exit
          )
          
          # Save exit info for vectorized equity curve
          exec_count <- exec_count + 1
          exec_info[[exec_count]] <- list(
            trade_id = ev$trade_id,
            forecast_id = pos$forecast_id,
            entry_date = pos$entry_date,
            exit_date = ev$date,
            exit_price = ev$price,
            shares_gross = pos$shares_gross,
            shares_net = pos$shares_net,
            invest_gross = pos$invest_gross,
            invest_net = pos$invest_net
          )
        }
        
        open_positions[[pos_key]] <- NULL
      }
    } else {
      tid <- ev$trade_id
      if (!executed[tid] && !is.na(net_cash) && net_cash > 0 && !is.na(ev$price)) {
        invest_gross <- gross_cash * position_pct
        invest_net <- net_cash * position_pct
        
        shares_gross <- invest_gross / ev$price
        shares_net <- (invest_net * (1 - TRANSACTION_COST_PCT)) / ev$price
        
        gross_cash <- gross_cash - invest_gross
        net_cash <- net_cash - invest_net
        
        open_positions[[as.character(tid)]] <- list(
          shares_gross = shares_gross,
          shares_net = shares_net,
          entry_price = ev$price,
          entry_date = ev$date,
          forecast_id = ev$forecast_id,
          invest_gross = invest_gross,
          invest_net = invest_net
        )
        
        executed[tid] <- TRUE
      }
    }
  }
  
  realized_dt <- if (realized_count > 0) rbindlist(realized_list[1:realized_count]) else data.table()
  
  # ============================================================================
  # VECTORIZED EQUITY CURVE BUILDING
  # ============================================================================
  
  equity_gross <- numeric(n_dates)
  equity_net <- numeric(n_dates)
  cash_gross_vec <- numeric(n_dates)
  cash_net_vec <- numeric(n_dates)
  
  if (exec_count > 0) {
    # Build executed trades data.table
    exec_dt <- rbindlist(exec_info[1:exec_count])
    
    # Create date index lookup table
    date_lookup <- data.table(date = all_dates, date_idx = seq_along(all_dates))
    setkey(date_lookup, date)
    
    # Add date indices via merge
    exec_dt <- merge(exec_dt, date_lookup[, .(entry_date = date, entry_idx = date_idx)], 
                     by = "entry_date", all.x = TRUE)
    exec_dt <- merge(exec_dt, date_lookup[, .(exit_date = date, exit_idx = date_idx)],
                     by = "exit_date", all.x = TRUE)
    
    # Track which trades exit WITHIN the period (exit_idx found) vs OUTSIDE (exit_idx NA)
    exec_dt[, exit_in_period := !is.na(exit_idx)]
    exec_dt[is.na(exit_idx), exit_idx := n_dates]  # Trades without exits hold until end of period
    exec_dt[, row_id := .I]
    
    # Split by whether position exits WITHIN the period
    # CLOSED (exit within period): exclude exit_idx (cash has proceeds on exit day)
    # OPEN (no exit or exit outside period): include through n_dates
    closed_trades <- exec_dt[exit_in_period == TRUE & exit_idx > entry_idx]
    open_trades <- exec_dt[exit_in_period == FALSE]  # Includes both no-exit and exit-outside-period
    
    holdings_list <- list()
    
    if (nrow(closed_trades) > 0) {
      holdings_list[[1]] <- closed_trades[, {
        date_range <- entry_idx:(exit_idx - 1L)  # Exclude exit day
        n <- length(date_range)
        .(date_idx = date_range,
          shares_gross = rep(shares_gross, n),
          shares_net = rep(shares_net, n))
      }, by = .(row_id, forecast_id)][, row_id := NULL]
    }
    
    if (nrow(open_trades) > 0) {
      holdings_list[[2]] <- open_trades[, {
        date_range <- entry_idx:exit_idx  # Include through period end
        n <- length(date_range)
        .(date_idx = date_range,
          shares_gross = rep(shares_gross, n),
          shares_net = rep(shares_net, n))
      }, by = .(row_id, forecast_id)][, row_id := NULL]
    }
    
    if (length(holdings_list) > 0) {
      holdings <- rbindlist(holdings_list)
    } else {
      holdings <- data.table(date_idx = integer(0), forecast_id = character(0),
                              shares_gross = numeric(0), shares_net = numeric(0))
    }
    
    if (nrow(holdings) > 0) {
      # Join with prices using pre-computed price_matrix if available
      if (!is.null(price_matrix)) {
        # price_matrix is a data.table with date_idx, forecast_id, value
        holdings <- merge(holdings, price_matrix, by = c("date_idx", "forecast_id"), all.x = TRUE)
      } else {
        # Fallback: join with dt
        holdings[, date := all_dates[date_idx]]
        setkey(dt, forecast_id, date)
        holdings <- merge(holdings, dt[, .(forecast_id, date, value)], by = c("forecast_id", "date"), all.x = TRUE)
      }
      
      # Calculate market values
      holdings[, `:=`(
        market_gross = shares_gross * value,
        market_net = shares_net * value
      )]
      
      # Aggregate by date
      market_by_date <- holdings[, .(
        market_gross = sum(market_gross, na.rm = TRUE),
        market_net = sum(market_net, na.rm = TRUE)
      ), by = date_idx]
      setkey(market_by_date, date_idx)
    } else {
      market_by_date <- data.table(date_idx = integer(0), market_gross = numeric(0), market_net = numeric(0))
    }
    
    # Build cash vectors using entry/exit events (use pre-computed indices)
    entry_events <- exec_dt[, .(date_idx = entry_idx, type = "entry",
                                 gross_delta = -invest_gross, net_delta = -invest_net)]
    
    # Only create exit events for trades that exited WITHIN the period
    exit_events <- exec_dt[exit_in_period == TRUE, .(date_idx = exit_idx + 1L, type = "exit",
                                gross_delta = shares_gross * exit_price,
                                net_delta = shares_net * exit_price * (1 - TRANSACTION_COST_PCT))]
    
    all_cash_events <- rbind(entry_events, exit_events)
    setorder(all_cash_events, date_idx, type)
    
    # Build cash vectors using vectorized aggregation
    cash_agg <- all_cash_events[, .(
      gross_delta = sum(gross_delta),
      net_delta = sum(net_delta)
    ), by = date_idx]
    
    cash_changes_gross <- rep(0, n_dates)
    cash_changes_net <- rep(0, n_dates)
    cash_changes_gross[cash_agg$date_idx] <- cash_agg$gross_delta
    cash_changes_net[cash_agg$date_idx] <- cash_agg$net_delta
    
    cash_gross_vec <- INITIAL_CAPITAL + cumsum(cash_changes_gross)
    cash_net_vec <- INITIAL_CAPITAL + cumsum(cash_changes_net)
    
    # Combine cash and market value for equity (vectorized)
    market_gross_vec <- rep(0, n_dates)
    market_net_vec <- rep(0, n_dates)
    if (nrow(market_by_date) > 0) {
      market_gross_vec[market_by_date$date_idx] <- market_by_date$market_gross
      market_net_vec[market_by_date$date_idx] <- market_by_date$market_net
    }
    
    equity_gross <- cash_gross_vec + market_gross_vec
    equity_net <- cash_net_vec + market_net_vec
  } else {
    equity_gross <- rep(INITIAL_CAPITAL, n_dates)
    equity_net <- rep(INITIAL_CAPITAL, n_dates)
    cash_gross_vec <- rep(INITIAL_CAPITAL, n_dates)
    cash_net_vec <- rep(INITIAL_CAPITAL, n_dates)
  }
  
  list(
    realized = realized_dt,
    equity_gross = equity_gross,
    equity_net = equity_net,
    cash_gross = cash_gross_vec,
    cash_net = cash_net_vec
  )
}

# ==============================================================================
# BUY AND HOLD
# ==============================================================================

calculate_buy_and_hold <- function(dt) {
  stock_endpoints <- dt[, .(
    first_price = value[which.min(date)],
    last_price = value[which.max(date)]
  ), by = forecast_id]
  
  stock_endpoints <- stock_endpoints[!is.na(first_price) & !is.na(last_price) & first_price > 0]
  n_stocks <- nrow(stock_endpoints)
  if (n_stocks == 0) return(list(gross_return = NA_real_, net_return = NA_real_))
  
  per_stock <- INITIAL_CAPITAL / n_stocks
  
  gross_final <- sum((stock_endpoints$last_price / stock_endpoints$first_price) * per_stock, na.rm = TRUE)
  net_final <- sum((stock_endpoints$last_price / stock_endpoints$first_price) * per_stock * NET_MULTIPLIER, na.rm = TRUE)
  
  list(
    gross_return = (gross_final - INITIAL_CAPITAL) / INITIAL_CAPITAL,
    net_return = (net_final - INITIAL_CAPITAL) / INITIAL_CAPITAL
  )
}

# ==============================================================================
# COMPUTE METRICS
# ==============================================================================

compute_metrics <- function(strategy_name, refit_name, exit_strategy_name, realized, 
                            equity_gross, equity_net, cash_gross, cash_net, 
                            n_years, bh_return_gross, bh_return_net) {
  
  if (nrow(realized) == 0) {
    empty <- data.table(
      strategy = strategy_name,
      refit = refit_name,
      exit_strategy = exit_strategy_name,
      total_events = 0,
      pct_positive = NA_real_,
      n_winners = 0,
      n_losers = 0,
      mean_return = NA_real_,
      median_return = NA_real_,
      mean_duration = NA_real_,
      max_duration = NA_integer_,
      n_forced_exits = 0,
      total_return = NA_real_,
      cagr = NA_real_,
      bh_return = NA_real_,
      excess_return = NA_real_,
      sharpe_ratio = NA_real_,
      sortino_ratio = NA_real_,
      calmar_ratio = NA_real_,
      volatility = NA_real_,
      skewness = NA_real_,
      kurtosis = NA_real_,
      max_drawdown = NA_real_,
      avg_exposure = NA_real_,
      p_binom = NA_real_,
      p_wilcoxon = NA_real_,
      return_per_event = NA_real_,
      return_per_exposure = NA_real_
    )
    return(list(gross = empty, net = copy(empty)))
  }
  
  n_events <- nrow(realized)
  
  gross_total_ret <- tail(equity_gross, 1) / INITIAL_CAPITAL - 1
  gross_cagr <- (1 + gross_total_ret)^(1/n_years) - 1
  gross_excess <- gross_total_ret - bh_return_gross
  gross_avg_exposure <- calc_avg_exposure(cash_gross, equity_gross)
  gross_return_per_exposure <- if (!is.na(gross_avg_exposure) && gross_avg_exposure > 0) {
    gross_excess / gross_avg_exposure
  } else {
    NA_real_
  }
  
  gross_metrics <- data.table(
    strategy = strategy_name,
    refit = refit_name,
    exit_strategy = exit_strategy_name,
    total_events = n_events,
    pct_positive = mean(realized$gross_return > 0) * 100,
    n_winners = sum(realized$gross_return > 0),
    n_losers = sum(realized$gross_return <= 0),
    mean_return = mean(realized$gross_return),
    median_return = median(realized$gross_return),
    mean_duration = mean(realized$duration_days),
    max_duration = max(realized$duration_days),
    n_forced_exits = sum(realized$forced_exit),
    total_return = gross_total_ret,
    cagr = gross_cagr,
    bh_return = bh_return_gross,
    excess_return = gross_excess,
    sharpe_ratio = calc_sharpe(equity_gross),
    sortino_ratio = calc_sortino(equity_gross),
    calmar_ratio = calc_calmar(equity_gross, n_years),
    volatility = calc_volatility(equity_gross),
    skewness = calc_skewness(equity_gross),
    kurtosis = calc_kurtosis(equity_gross),
    max_drawdown = calc_max_drawdown(equity_gross),
    avg_exposure = gross_avg_exposure,
    p_binom = tryCatch(binom.test(sum(realized$gross_return > 0), n_events, 0.5, "greater")$p.value, error = function(e) NA),
    p_wilcoxon = tryCatch(wilcox.test(realized$gross_return, mu = 0, alternative = "greater", exact = FALSE)$p.value, error = function(e) NA),
    return_per_event = if (n_events > 0) gross_excess / n_events else NA_real_,
    return_per_exposure = gross_return_per_exposure
  )
  
  net_total_ret <- tail(equity_net, 1) / INITIAL_CAPITAL - 1
  net_cagr <- (1 + net_total_ret)^(1/n_years) - 1
  net_excess <- net_total_ret - bh_return_net
  net_avg_exposure <- calc_avg_exposure(cash_net, equity_net)
  net_return_per_exposure <- if (!is.na(net_avg_exposure) && net_avg_exposure > 0) {
    net_excess / net_avg_exposure
  } else {
    NA_real_
  }
  
  net_metrics <- data.table(
    strategy = strategy_name,
    refit = refit_name,
    exit_strategy = exit_strategy_name,
    total_events = n_events,
    pct_positive = mean(realized$net_return > 0) * 100,
    n_winners = sum(realized$net_return > 0),
    n_losers = sum(realized$net_return <= 0),
    mean_return = mean(realized$net_return),
    median_return = median(realized$net_return),
    mean_duration = mean(realized$duration_days),
    max_duration = max(realized$duration_days),
    n_forced_exits = sum(realized$forced_exit),
    total_return = net_total_ret,
    cagr = net_cagr,
    bh_return = bh_return_net,
    excess_return = net_excess,
    sharpe_ratio = calc_sharpe(equity_net),
    sortino_ratio = calc_sortino(equity_net),
    calmar_ratio = calc_calmar(equity_net, n_years),
    volatility = calc_volatility(equity_net),
    skewness = calc_skewness(equity_net),
    kurtosis = calc_kurtosis(equity_net),
    max_drawdown = calc_max_drawdown(equity_net),
    avg_exposure = net_avg_exposure,
    p_binom = tryCatch(binom.test(sum(realized$net_return > 0), n_events, 0.5, "greater")$p.value, error = function(e) NA),
    p_wilcoxon = tryCatch(wilcox.test(realized$net_return, mu = 0, alternative = "greater", exact = FALSE)$p.value, error = function(e) NA),
    return_per_event = if (n_events > 0) net_excess / n_events else NA_real_,
    return_per_exposure = net_return_per_exposure
  )
  
  list(gross = gross_metrics, net = net_metrics)
}

# ==============================================================================
# EXCEL OUTPUT
# ==============================================================================

write_excel_output <- function(results_by_period, filepath) {
  wb <- createWorkbook()
  
  for (period_name in names(results_by_period)) {
    addWorksheet(wb, period_name)
    writeData(wb, period_name, results_by_period[[period_name]])
    
    pct_cols <- which(names(results_by_period[[period_name]]) %in% 
                        c("mean_return", "median_return", "total_return",
                          "cagr", "bh_return", "excess_return", "volatility", "max_drawdown", "avg_exposure"))
    if (length(pct_cols) > 0) {
      addStyle(wb, period_name, 
               style = createStyle(numFmt = "0.00%"),
               rows = 2:(nrow(results_by_period[[period_name]]) + 1),
               cols = pct_cols, gridExpand = TRUE)
    }
    
    # pct_positive is already 0-100 scale, format as number not percentage
    pct_pos_col <- which(names(results_by_period[[period_name]]) == "pct_positive")
    if (length(pct_pos_col) > 0) {
      addStyle(wb, period_name,
               style = createStyle(numFmt = "0.00"),
               rows = 2:(nrow(results_by_period[[period_name]]) + 1),
               cols = pct_pos_col, gridExpand = TRUE)
    }
  }
  
  saveWorkbook(wb, filepath, overwrite = TRUE)
}

# ==============================================================================
# MAIN
# ==============================================================================

cat(sprintf("Loading data from %s...\n", INPUT_FILE))
full_data <- fread(INPUT_FILE)
full_data[, date := as.Date(date, format = "%m/%d/%y")]
setorder(full_data, forecast_id, date)

cat(sprintf("Loaded %d rows, %d stocks\n", nrow(full_data), uniqueN(full_data$forecast_id)))
cat(sprintf("Date range: %s to %s\n\n", min(full_data$date), max(full_data$date)))

full_data <- calculate_indicators(full_data)
full_data <- generate_signals(full_data)

# Count signals for verification
cat("\n=== SIGNAL COUNTS (for verification) ===\n")
entry_cols <- grep("^entry_", names(full_data), value = TRUE)
for (col in entry_cols) {
  n_signals <- sum(full_data[[col]], na.rm = TRUE)
  cat(sprintf("  %s: %d signals\n", col, n_signals))
}
cat("\n")

# ==============================================================================
# PHASE 1: PRE-COMPUTE ALL TRADES FOR FULL 20-YEAR PERIOD (ONCE)
# ==============================================================================

cat(rep("=", 80), "\n", sep = "")
cat("PHASE 1: PRE-COMPUTING TRADES FOR FULL DATE RANGE\n")
cat(rep("=", 80), "\n\n", sep = "")

# Use full data for trade computation
full_all_dates <- sort(unique(full_data$date))
cat(sprintf("Full date range: %s to %s (%d trading days)\n", 
            min(full_all_dates), max(full_all_dates), length(full_all_dates)))

# Cache: trades_cache[[strategy_name]] = trades data.table (for FULL period)
trades_cache <- list()

t0_phase1 <- Sys.time()
for (strat_idx in seq_along(STRATEGIES)) {
  strat <- STRATEGIES[[strat_idx]]
  t0 <- Sys.time()
  trades <- compute_potential_trades(full_data, strat$entry, strat$exit)
  trades_cache[[strat$name]] <- trades
  elapsed <- as.numeric(Sys.time() - t0, units = "secs")
  cat(sprintf("  [%2d/%d] %s: %d potential trades (%.2fs)\n", 
              strat_idx, length(STRATEGIES), strat$name, nrow(trades), elapsed))
}
elapsed_phase1 <- as.numeric(Sys.time() - t0_phase1, units = "mins")
cat(sprintf("\nPhase 1 complete: %.2f minutes\n\n", elapsed_phase1))

# ==============================================================================
# PHASE 2: APPLY POSITION SIZES AND PERIOD FILTERS (USES CACHED TRADES)
# ==============================================================================

cat(rep("=", 80), "\n", sep = "")
cat("PHASE 2: APPLYING POSITION SIZES AND PERIOD FILTERS\n")
cat(rep("=", 80), "\n\n", sep = "")

for (pos_cfg in POSITION_SIZES) {
  pos_name <- pos_cfg$name
  pos_pct <- pos_cfg$pct
  
  cat(rep("-", 60), "\n", sep = "")
  cat(sprintf("POSITION SIZE: %s (%.0f%%)\n", pos_name, pos_pct * 100))
  cat(rep("-", 60), "\n\n", sep = "")
  
  output_dir <- paste0("benchmark_results_", pos_name)
  if (!dir.exists(output_dir)) dir.create(output_dir)
  
  results_gross_by_period <- list()
  results_net_by_period <- list()
  
  for (period in PERIODS) {
    cat(sprintf("  PERIOD: %s (%s)\n", period$name, period$label))
    
    # Filter full_data to period
    dt <- full_data[date >= period$start & date <= period$end]
    all_dates <- sort(unique(dt$date))
    n_trading_days <- length(all_dates)
    n_years <- n_trading_days / 252
    
    cat(sprintf("    %d trading days (%.2f years)\n", n_trading_days, n_years))
    
    bh <- calculate_buy_and_hold(dt)
    cat(sprintf("    B&H: Gross %.2f%%, Net %.2f%%\n", bh$gross_return * 100, bh$net_return * 100))
    
    period_results_gross <- list()
    period_results_net <- list()
    
    for (strat_idx in seq_along(STRATEGIES)) {
      strat <- STRATEGIES[[strat_idx]]
      
      t0 <- Sys.time()
      
      # GET CACHED TRADES and filter to period
      all_trades <- trades_cache[[strat$name]]
      trades <- all_trades[entry_date >= period$start & entry_date <= period$end]
      
      result <- apply_cash_constraints_event(trades, all_dates, dt, pos_pct)
      metrics <- compute_metrics(
        strat$name, strat$refit, strat$exit_strategy, result$realized,
        result$equity_gross, result$equity_net,
        result$cash_gross, result$cash_net,
        n_years, bh$gross_return, bh$net_return
      )
      elapsed <- as.numeric(Sys.time() - t0, units = "secs")
      
      n_realized <- nrow(result$realized)
      cat(sprintf("    [%2d/%d] %s: %d trades (%.2fs)\n", 
                  strat_idx, length(STRATEGIES), strat$name, n_realized, elapsed))
      
      period_results_gross[[strat$name]] <- metrics$gross
      period_results_net[[strat$name]] <- metrics$net
    }
    
    all_gross <- rbindlist(period_results_gross)
    all_net <- rbindlist(period_results_net)
    
    results_gross_by_period[[period$name]] <- all_gross
    results_net_by_period[[period$name]] <- all_net
    
    # Write intermediate CSVs - native vs patience split
    native_gross <- all_gross[exit_strategy == "native"]
    native_net <- all_net[exit_strategy == "native"]
    patience_gross <- all_gross[exit_strategy == "patience"]
    patience_net <- all_net[exit_strategy == "patience"]
    
    fwrite(native_gross, file.path(output_dir, sprintf("%s_native_GROSS.csv", period$name)))
    fwrite(native_net, file.path(output_dir, sprintf("%s_native_NET.csv", period$name)))
    fwrite(patience_gross, file.path(output_dir, sprintf("%s_patience_GROSS.csv", period$name)))
    fwrite(patience_net, file.path(output_dir, sprintf("%s_patience_NET.csv", period$name)))
    
    cat(sprintf("    Saved CSVs: %s_native/patience_GROSS/NET.csv\n", period$name))
    cat("\n")
  }
  
  gross_file <- file.path(output_dir, paste0("benchmark_", pos_name, "_GROSS.xlsx"))
  net_file <- file.path(output_dir, paste0("benchmark_", pos_name, "_NET.xlsx"))
  
  write_excel_output(results_gross_by_period, gross_file)
  write_excel_output(results_net_by_period, net_file)
  
  cat(sprintf("  Saved: %s\n", gross_file))
  cat(sprintf("  Saved: %s\n\n", net_file))
}

cat(rep("=", 80), "\n", sep = "")
cat("ALL COMPLETE\n")
cat(rep("=", 80), "\n", sep = "")
