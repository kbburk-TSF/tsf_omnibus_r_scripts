# ==============================================================================
# factor_validation_v4_1.R
# Version: 4.1
# Date: 2025-01-08
#
# FACTOR VALIDATION - FULLY PRE-COMPUTED
# Matches signal_validation_v3_0 architecture
#
# VERSION HISTORY:
#   v4.1  - RENAMED: Period labels to "GFC-Era" (2006-2015) and "Post-GFC" (2016-2025)
#   v4.0  - STUDY COMPLIANCE: Updated periods to 2006-2025, 2006-2015, 2016-2025
#         - REMOVED: Hard-coded UNIVERSE - now derived from input file
#         - ADDED: return_per_exposure metric (excess_return / avg_exposure)
#         - PLACEHOLDER: INPUT_FILE_PRICES for benchmark prices
#   v3.5  - FIXED: Native backtest now uses rebalance-date loop (~20-40 iter)
#         - Native entry eligibility depends on actual open positions, not precomputed
#         - Matches V2.3 logic: entrants = setdiff(factor_list, current_positions)
#   v3.4  - ADDED: Intermediate outputs (INTERMEDIATE_*.csv, PERIOD_COMPLETE_*.csv)
#         - ADDED: Final outputs (_EVENTS.csv, _EQUITY.csv)
#         - ADDED: all_events and all_equity accumulation with metadata
#   v3.3  - FIXED: buy_mode='single' check (was checking keys not forecast_ids)
#         - FIXED: patience exits now precomputed for Case 1 AND Case 2 entries
#   v3.2  - ADDED: Case 2 re-entry logic (vectorized candidates, checked at execution)
#   v3.1  - FIXED: net_return formula to match v2.3 (removed entry cost from denominator)
#   v3.0  - COMPLETE REWRITE: Pre-compute ALL signals vectorized
#
# LOOPS:
#   - Native backtest: Rebalance dates (~20-40 per period)
#   - TSF backtest: Entry events (~100-500 per config)
#   - NO daily date loops
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(openxlsx)
})

set.seed(42)

cat("================================================================================\n")
cat("FACTOR VALIDATION BACKTEST - v4.1 (JBEF STUDY COMPLIANCE)\n")
cat("================================================================================\n")

# ==============================================================================
# CONFIGURATION
# ==============================================================================

STRATEGY_NAME <- "ALL_FORECASTS"
REFIT_CADENCE <- "monthly"

INPUT_FILE_PRICES <- "PLACEHOLDER_BENCHMARK_PRICES.csv"  # TODO: Specify benchmark prices file
INPUT_FILE_FORECASTS <- "all_forecasts_final_monthly.csv"

REBALANCE_FREQS <- c("semiannual", "quarterly")

INITIAL_CAPITAL <- 100000
MAX_POSITIONS <- 10
N_FACTOR_STOCKS <- 10
TRANSACTION_COST_PCT <- 0.001
RISK_FREE_RATE <- 0.04

PATIENCE_DAYS <- c(0, 60, 90, 120, 180)
PATIENCE_TARGETS <- c(0.15, 0.10, 0.05, 0.02, 0.00)

# ==============================================================================
# TIME PERIODS (Updated for JBEF Study: 2006-2025)
# ==============================================================================

PERIODS <- list(
  list(name = "2006-2015", label = "GFC-Era",  start = as.Date("2006-01-01"), end = as.Date("2015-12-31")),
  list(name = "2016-2025", label = "Post-GFC", start = as.Date("2016-01-01"), end = as.Date("2025-12-31")),
  list(name = "2006-2025", label = "FULL",     start = as.Date("2006-01-01"), end = as.Date("2025-12-31"))
)

# ==============================================================================
# CONFIDENCE BANDS
# ==============================================================================

BANDS <- list(
  list(name = "ci85", lower_col = "ci85_low", upper_col = "ci85_high", prev_col = "prev_below_ci85"),
  list(name = "ci90", lower_col = "ci90_low", upper_col = "ci90_high", prev_col = "prev_below_ci90"),
  list(name = "ci95", lower_col = "ci95_low", upper_col = "ci95_high", prev_col = "prev_below_ci95")
)

# ==============================================================================
# FACTOR DEFINITIONS
# ==============================================================================

calc_momentum_12_1 <- function(prices_vec, date_idx) {
  if (date_idx <= 252) return(NA_real_)
  p_1m <- prices_vec[date_idx - 21]
  p_12m <- prices_vec[date_idx - 252]
  if (is.na(p_1m) || is.na(p_12m) || p_12m <= 0) return(NA_real_)
  (p_1m / p_12m) - 1
}

calc_volatility <- function(prices_vec, date_idx) {
  if (date_idx <= 252) return(NA_real_)
  prices_window <- prices_vec[(date_idx - 252):date_idx]
  if (sum(!is.na(prices_window)) < 200) return(NA_real_)
  log_rets <- diff(log(prices_window))
  log_rets <- log_rets[!is.na(log_rets)]
  if (length(log_rets) < 200) return(NA_real_)
  sd(log_rets) * sqrt(252)
}

calc_beta <- function(prices_vec, date_idx, market_rets) {
  if (date_idx <= 252) return(NA_real_)
  prices_window <- prices_vec[(date_idx - 252):date_idx]
  if (sum(!is.na(prices_window)) < 200) return(NA_real_)
  stock_rets <- diff(log(prices_window))
  mkt_window <- market_rets[(date_idx - 251):date_idx]
  valid <- !is.na(stock_rets) & !is.na(mkt_window)
  if (sum(valid) < 200) return(NA_real_)
  cov(stock_rets[valid], mkt_window[valid]) / var(mkt_window[valid])
}

calc_min_variance <- function(prices_vec, date_idx, market_rets) {
  if (date_idx <= 252) return(NA_real_)
  prices_window <- prices_vec[(date_idx - 252):date_idx]
  if (sum(!is.na(prices_window)) < 200) return(NA_real_)
  stock_rets <- diff(log(prices_window))
  mkt_window <- market_rets[(date_idx - 251):date_idx]
  valid <- !is.na(stock_rets) & !is.na(mkt_window)
  if (sum(valid) < 200) return(NA_real_)
  
  stock_rets_valid <- stock_rets[valid]
  mkt_rets_valid <- mkt_window[valid]
  
  beta <- cov(stock_rets_valid, mkt_rets_valid) / var(mkt_rets_valid)
  total_var <- var(stock_rets_valid)
  market_var <- var(mkt_rets_valid)
  idio_var <- total_var - (beta^2 * market_var)
  if (idio_var < 0) idio_var <- 0.0001
  sqrt(idio_var) * sqrt(252)
}

FACTORS <- list(
  list(name = "momentum_12_1",   calc_fn = calc_momentum_12_1, higher_better = TRUE,  needs_market = FALSE),
  list(name = "high_volatility", calc_fn = calc_volatility,   higher_better = TRUE,  needs_market = FALSE),
  list(name = "high_beta",       calc_fn = calc_beta,         higher_better = TRUE,  needs_market = TRUE),
  list(name = "low_volatility",  calc_fn = calc_volatility,   higher_better = FALSE, needs_market = FALSE),
  list(name = "low_beta",        calc_fn = calc_beta,         higher_better = FALSE, needs_market = TRUE),
  list(name = "min_variance",    calc_fn = calc_min_variance, higher_better = FALSE, needs_market = TRUE)
)

# ==============================================================================
# TSF CONFIGURATIONS
# ==============================================================================

TSF_CONFIGS <- list(
  list(name = "tsf_single_native",   buy_mode = "single", exit_mode = "native"),
  list(name = "tsf_single_baseline", buy_mode = "single", exit_mode = "baseline"),
  list(name = "tsf_single_patience", buy_mode = "single", exit_mode = "patience"),
  list(name = "tsf_multi_native",    buy_mode = "multi",  exit_mode = "native"),
  list(name = "tsf_multi_baseline",  buy_mode = "multi",  exit_mode = "baseline"),
  list(name = "tsf_multi_patience",  buy_mode = "multi",  exit_mode = "patience")
)

# ==============================================================================
# HELPER FUNCTIONS
# ==============================================================================

get_patience_target <- function(days_held) {
  idx <- findInterval(days_held, PATIENCE_DAYS)
  if (idx < 1) idx <- 1
  if (idx > length(PATIENCE_TARGETS)) idx <- length(PATIENCE_TARGETS)
  PATIENCE_TARGETS[idx]
}

get_rebalance_dates <- function(all_dates, freq) {
  dt <- data.table(date = all_dates)
  dt[, `:=`(year = year(date), month = month(date), quarter = quarter(date))]
  
  if (freq == "monthly") {
    rb <- dt[, .SD[which.min(date)], by = .(year, month)]
  } else if (freq == "quarterly") {
    rb <- dt[, .SD[which.min(date)], by = .(year, quarter)]
  } else if (freq == "semiannual") {
    dt[, half := fifelse(month <= 6, 1L, 2L)]
    rb <- dt[, .SD[which.min(date)], by = .(year, half)]
  }
  sort(unique(rb$date))
}

# ==============================================================================
# METRIC FUNCTIONS
# ==============================================================================

calc_sharpe <- function(equity_vec) {
  if (length(equity_vec) < 10) return(NA_real_)
  daily_rets <- diff(equity_vec) / head(equity_vec, -1)
  daily_rets <- daily_rets[is.finite(daily_rets)]
  if (length(daily_rets) < 10 || sd(daily_rets) == 0) return(NA_real_)
  (mean(daily_rets) * 252 - RISK_FREE_RATE) / (sd(daily_rets) * sqrt(252))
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

calc_max_drawdown <- function(equity_vec) {
  if (length(equity_vec) < 2) return(NA_real_)
  running_max <- cummax(equity_vec)
  drawdowns <- (equity_vec - running_max) / running_max
  min(drawdowns, na.rm = TRUE)
}

calc_volatility_metric <- function(equity_vec) {
  if (length(equity_vec) < 10) return(NA_real_)
  daily_rets <- diff(equity_vec) / head(equity_vec, -1)
  daily_rets <- daily_rets[is.finite(daily_rets)]
  if (length(daily_rets) < 10) return(NA_real_)
  sd(daily_rets) * sqrt(252)
}

calc_skewness <- function(equity_vec) {
  if (length(equity_vec) < 10) return(NA_real_)
  daily_rets <- diff(equity_vec) / head(equity_vec, -1)
  daily_rets <- daily_rets[is.finite(daily_rets)]
  n <- length(daily_rets)
  if (n < 10) return(NA_real_)
  m <- mean(daily_rets); s <- sd(daily_rets)
  if (s <= 0) return(NA_real_)
  (n / ((n-1) * (n-2))) * sum(((daily_rets - m) / s)^3)
}

calc_kurtosis <- function(equity_vec) {
  if (length(equity_vec) < 10) return(NA_real_)
  daily_rets <- diff(equity_vec) / head(equity_vec, -1)
  daily_rets <- daily_rets[is.finite(daily_rets)]
  n <- length(daily_rets)
  if (n < 10) return(NA_real_)
  m <- mean(daily_rets); s <- sd(daily_rets)
  if (s <= 0) return(NA_real_)
  ((n * (n+1)) / ((n-1) * (n-2) * (n-3))) * sum(((daily_rets - m) / s)^4) - 
    (3 * (n-1)^2) / ((n-2) * (n-3))
}

# ==============================================================================
# PRE-COMPUTE: FACTOR LISTS (ALL REBALANCE DATES, ALL FACTORS)
# Now uses UNIVERSE derived from input file
# ==============================================================================

precompute_all_factor_lists <- function(price_list, all_dates, market_rets, universe) {
  # Returns: data.table(rebalance_date, factor_name, forecast_id, rank)
  # For ALL possible rebalance dates (monthly granularity covers all freqs)
  
  cat("  Pre-computing factor lists for all dates...\n")
  
  # Get monthly rebalance dates (superset of quarterly/semiannual)
  monthly_rb <- get_rebalance_dates(all_dates, "monthly")
  
  results <- vector("list", length(monthly_rb) * length(FACTORS))
  idx <- 0
  
  for (rb_date in monthly_rb) {
    date_idx <- which(all_dates == rb_date)
    
    for (factor_def in FACTORS) {
      scores <- numeric(length(universe))
      names(scores) <- universe
      
      for (tk in universe) {
        prices_vec <- price_list[[tk]]
        if (is.null(prices_vec)) {
          scores[tk] <- NA_real_
          next
        }
        
        if (factor_def$needs_market) {
          scores[tk] <- factor_def$calc_fn(prices_vec, date_idx, market_rets)
        } else {
          scores[tk] <- factor_def$calc_fn(prices_vec, date_idx)
        }
      }
      
      valid_scores <- scores[!is.na(scores)]
      if (length(valid_scores) >= N_FACTOR_STOCKS) {
        if (factor_def$higher_better) {
          sorted <- sort(valid_scores, decreasing = TRUE)
        } else {
          sorted <- sort(valid_scores, decreasing = FALSE)
        }
        
        top10 <- names(sorted)[1:N_FACTOR_STOCKS]
        
        idx <- idx + 1
        results[[idx]] <- data.table(
          rebalance_date = rb_date,
          factor_name = factor_def$name,
          forecast_id = top10,
          rank = 1:N_FACTOR_STOCKS
        )
      }
    }
  }
  
  rbindlist(results[1:idx])
}

# ==============================================================================
# PRE-COMPUTE: CASE 1 TSF ENTRIES (ALL BANDS)
# ==============================================================================

precompute_all_case1_entries <- function(forecast_dt, price_dt) {
  # Returns: data.table(band, forecast_id, entry_date, entry_price)
  
  cat("  Pre-computing Case 1 entries for all bands...\n")
  
  # Merge forecast with prices
  merged <- merge(
    forecast_dt,
    price_dt[, .(forecast_id, date, price = value)],
    by = c("forecast_id", "date"),
    all.x = TRUE
  )
  
  results <- list()
  
  for (band in BANDS) {
    lower_col <- band$lower_col
    prev_col <- band$prev_col
    
    # Case 1: prev_below == 0 AND price < lower_band
    entries <- merged[!is.na(price) & !is.na(get(lower_col)) & !is.na(get(prev_col)) &
                        price < get(lower_col) & get(prev_col) == 0,
                      .(forecast_id, entry_date = date, entry_price = price)]
    entries[, band := band$name]
    
    results[[band$name]] <- entries
  }
  
  rbindlist(results)
}

# ==============================================================================
# PRE-COMPUTE: CASE 2 CANDIDATES (ALL BANDS)
# Case 2: prev_below == 1 AND price < lower_band
# These are RE-ENTRY candidates - actual qualification requires
# last_sell_date >= entry_date - 1 (checked at execution time)
# ==============================================================================

precompute_all_case2_candidates <- function(forecast_dt, price_dt) {
  # Returns: data.table(band, forecast_id, entry_date, entry_price)
  
  cat("  Pre-computing Case 2 candidates for all bands...\n")
  
  merged <- merge(
    forecast_dt,
    price_dt[, .(forecast_id, date, price = value)],
    by = c("forecast_id", "date"),
    all.x = TRUE
  )
  
  results <- list()
  
  for (band in BANDS) {
    lower_col <- band$lower_col
    prev_col <- band$prev_col
    
    # Case 2 candidate: prev_below == 1 AND price < lower_band
    candidates <- merged[!is.na(price) & !is.na(get(lower_col)) & !is.na(get(prev_col)) &
                          price < get(lower_col) & get(prev_col) == 1,
                        .(forecast_id, entry_date = date, entry_price = price)]
    candidates[, band := band$name]
    
    results[[band$name]] <- candidates
  }
  
  rbindlist(results)
}

# ==============================================================================
# PRE-COMPUTE: BASELINE EXIT SIGNALS (ALL BANDS)
# ==============================================================================

precompute_all_baseline_exits <- function(forecast_dt, price_dt) {
  # Returns: data.table(band, forecast_id, exit_date, exit_price)
  
  cat("  Pre-computing baseline exit signals for all bands...\n")
  
  merged <- merge(
    forecast_dt,
    price_dt[, .(forecast_id, date, price = value)],
    by = c("forecast_id", "date"),
    all.x = TRUE
  )
  
  results <- list()
  
  for (band in BANDS) {
    upper_col <- band$upper_col
    
    # Baseline exit: price > upper_band
    exits <- merged[!is.na(price) & !is.na(get(upper_col)) & price > get(upper_col),
                    .(forecast_id, exit_date = date, exit_price = price)]
    exits[, band := band$name]
    
    results[[band$name]] <- exits
  }
  
  rbindlist(results)
}

# ==============================================================================
# PRE-COMPUTE: PATIENCE EXIT SIGNALS
# ==============================================================================

precompute_patience_exits <- function(forecast_dt, price_dt, all_entries, band) {
  # For each entry, find FIRST date where patience exit condition is met
  # Returns: data.table(forecast_id, entry_date, exit_date, exit_price, exit_reason)
  
  upper_col <- band$upper_col
  band_name <- band$name
  
  # Filter entries for this band
  entries <- all_entries[band == band_name]
  if (nrow(entries) == 0) return(data.table())
  
  # Merge prices with forecasts for upper band
  price_fc <- merge(
    price_dt[, .(forecast_id, date, price = value)],
    forecast_dt[, .(forecast_id, date, upper = get(upper_col))],
    by = c("forecast_id", "date"),
    all.x = TRUE
  )
  
  # For each entry, find exit
  results <- vector("list", nrow(entries))
  
  for (i in seq_len(nrow(entries))) {
    fid <- entries$forecast_id[i]
    entry_date <- entries$entry_date[i]
    entry_price <- entries$entry_price[i]
    
    # Get all prices after entry for this stock
    candidates <- price_fc[forecast_id == fid & date > entry_date]
    if (nrow(candidates) == 0) {
      results[[i]] <- data.table(
        forecast_id = fid, entry_date = entry_date,
        exit_date = as.Date(NA), exit_price = NA_real_, exit_reason = "no_exit"
      )
      next
    }
    
    candidates[, days_held := as.numeric(date - entry_date)]
    candidates[, current_return := (price / entry_price) - 1]
    
    # Patience exit conditions:
    # 1. days_held >= 180 -> forced exit
    # 2. price > upper AND current_return > 0 -> upper_band_profit
    # 3. current_return >= patience_target(days_held)
    
    candidates[, patience_target := sapply(days_held, get_patience_target)]
    
    candidates[, exit_forced180 := days_held >= 180]
    candidates[, exit_upper_profit := !is.na(upper) & price > upper & current_return > 0]
    candidates[, exit_patience := current_return >= patience_target]
    
    candidates[, should_exit := exit_forced180 | exit_upper_profit | exit_patience]
    
    exit_candidates <- candidates[should_exit == TRUE]
    
    if (nrow(exit_candidates) == 0) {
      results[[i]] <- data.table(
        forecast_id = fid, entry_date = entry_date,
        exit_date = as.Date(NA), exit_price = NA_real_, exit_reason = "no_exit"
      )
    } else {
      first_exit <- exit_candidates[which.min(date)]
      
      # Determine exit reason (priority: forced180 > upper_profit > patience)
      if (first_exit$exit_forced180) {
        reason <- "forced_180"
      } else if (first_exit$exit_upper_profit) {
        reason <- "upper_band_profit"
      } else {
        reason <- sprintf("patience_%.0f", first_exit$patience_target * 100)
      }
      
      results[[i]] <- data.table(
        forecast_id = fid, entry_date = entry_date,
        exit_date = first_exit$date, exit_price = first_exit$price, 
        exit_reason = reason
      )
    }
  }
  
  rbindlist(results)
}

# ==============================================================================
# EXPAND FACTOR MEMBERSHIP TO ALL DATES
# ==============================================================================

expand_factor_membership <- function(factor_lists_dt, rebalance_dates, all_dates, period) {
  # Expand rebalance-date factor lists to all trading dates (carry forward)
  # Returns: data.table(date, forecast_id) for all dates in period
  
  period_dates <- all_dates[all_dates >= period$start & all_dates <= period$end]
  period_rb <- rebalance_dates[rebalance_dates >= period$start & rebalance_dates <= period$end]
  
  if (length(period_rb) == 0) return(data.table())
  
  results <- list()
  
  for (i in seq_along(period_rb)) {
    rb_date <- period_rb[i]
    next_rb <- if (i < length(period_rb)) period_rb[i + 1] else tail(period_dates, 1) + 1
    
    members <- factor_lists_dt[rebalance_date == rb_date, forecast_id]
    if (length(members) == 0) next
    
    # Valid from rb_date to day before next_rb
    valid_dates <- period_dates[period_dates >= rb_date & period_dates < next_rb]
    
    if (length(valid_dates) > 0) {
      results[[length(results) + 1]] <- CJ(date = valid_dates, forecast_id = members)
    }
  }
  
  if (length(results) == 0) return(data.table())
  
  membership <- rbindlist(results)
  setkey(membership, date, forecast_id)
  membership
}

# ==============================================================================
# GENERATE NATIVE TRADES (REBALANCE-DATE LOOP)
# Entry eligibility depends on actual open positions, not precomputed transitions
# Matches V2.3 logic: entrants = setdiff(factor_list, current_positions)
# ==============================================================================

generate_native_trades_precomputed <- function(factor_lists_dt, price_dt, 
                                                rebalance_dates, period) {
  
  period_dates <- sort(unique(price_dt[date >= period$start & date <= period$end, date]))
  period_rb <- rebalance_dates[rebalance_dates >= period$start & rebalance_dates <= period$end]
  period_end <- tail(period_dates, 1)
  
  if (length(period_rb) == 0 || nrow(factor_lists_dt) == 0) {
    return(data.table())
  }
  
  # Build price lookup
  setkey(price_dt, forecast_id, date)
  
  cash <- INITIAL_CAPITAL
  positions <- list()  # list of position objects
  events_list <- list()
  
  # REBALANCE-DATE LOOP (~20-40 iterations per period)
  for (rb_date in period_rb) {
    
    # Get today's prices
    today_prices <- price_dt[date == rb_date]
    price_map <- setNames(today_prices$value, today_prices$forecast_id)
    
    # Get factor list for this date
    factor_list <- factor_lists_dt[rebalance_date == rb_date, forecast_id]
    
    if (length(factor_list) < N_FACTOR_STOCKS) next
    
    # Current position IDs
    current_pos_ids <- sapply(positions, function(p) p$forecast_id)
    
    # Determine keepers, exits, entrants (V2.3 logic)
    keepers <- intersect(current_pos_ids, factor_list)
    exits <- setdiff(current_pos_ids, factor_list)
    entrants <- setdiff(factor_list, current_pos_ids)
    
    # Process EXITS
    if (length(exits) > 0) {
      pos_to_remove <- c()
      for (i in seq_along(positions)) {
        pos <- positions[[i]]
        if (pos$forecast_id %in% exits) {
          exit_price <- price_map[pos$forecast_id]
          if (!is.na(exit_price)) {
            proceeds <- pos$shares * exit_price * (1 - TRANSACTION_COST_PCT)
            net_ret <- (proceeds / pos$position_value) - 1
            duration <- as.numeric(rb_date - pos$entry_date)
            
            events_list[[length(events_list) + 1]] <- data.table(
              forecast_id = pos$forecast_id,
              entry_date = pos$entry_date,
              exit_date = rb_date,
              entry_price = pos$entry_price,
              exit_price = exit_price,
              shares = pos$shares,
              position_value = pos$position_value,
              net_return = net_ret,
              duration_days = duration,
              exit_reason = "factor_exit",
              forced_exit = FALSE
            )
            
            cash <- cash + proceeds
            pos_to_remove <- c(pos_to_remove, i)
          }
        }
      }
      if (length(pos_to_remove) > 0) {
        positions <- positions[-pos_to_remove]
      }
    }
    
    # Process ENTRIES
    if (length(entrants) > 0) {
      n_slots <- MAX_POSITIONS - length(positions)
      to_open <- head(entrants, n_slots)
      
      if (length(to_open) > 0 && cash > 0) {
        position_size <- cash / length(to_open)
        
        for (tk in to_open) {
          entry_price <- price_map[tk]
          if (!is.na(entry_price) && entry_price > 0) {
            cost <- position_size * (1 + TRANSACTION_COST_PCT)
            if (cost <= cash) {
              shares <- position_size / entry_price
              positions[[length(positions) + 1]] <- list(
                forecast_id = tk,
                shares = shares,
                entry_date = rb_date,
                entry_price = entry_price,
                position_value = position_size
              )
              cash <- cash - cost
            }
          }
        }
      }
    }
  }
  
  # Close remaining positions at period end
  if (length(positions) > 0) {
    end_prices <- price_dt[date == period_end]
    end_price_map <- setNames(end_prices$value, end_prices$forecast_id)
    
    for (pos in positions) {
      exit_price <- end_price_map[pos$forecast_id]
      if (!is.na(exit_price)) {
        proceeds <- pos$shares * exit_price * (1 - TRANSACTION_COST_PCT)
        net_ret <- (proceeds / pos$position_value) - 1
        duration <- as.numeric(period_end - pos$entry_date)
        
        events_list[[length(events_list) + 1]] <- data.table(
          forecast_id = pos$forecast_id,
          entry_date = pos$entry_date,
          exit_date = period_end,
          entry_price = pos$entry_price,
          exit_price = exit_price,
          shares = pos$shares,
          position_value = pos$position_value,
          net_return = net_ret,
          duration_days = duration,
          exit_reason = "period_end",
          forced_exit = TRUE
        )
      }
    }
  }
  
  if (length(events_list) == 0) return(data.table())
  
  rbindlist(events_list)
}

# ==============================================================================
# GENERATE TSF TRADES (PRE-COMPUTED)
# ==============================================================================

generate_tsf_trades_precomputed <- function(case1_entries, case2_candidates,
                                             baseline_exits, patience_exits, 
                                             factor_membership, factor_lists_dt, 
                                             price_dt, rebalance_dates, period, 
                                             band, tsf_config) {
  
  period_dates <- sort(unique(price_dt[date >= period$start & date <= period$end, date]))
  period_rb <- rebalance_dates[rebalance_dates >= period$start & rebalance_dates <= period$end]
  period_end <- tail(period_dates, 1)
  
  buy_mode <- tsf_config$buy_mode
  exit_mode <- tsf_config$exit_mode
  band_name <- band$name
  
  # Filter Case 1 entries for this band and period
  c1_entries <- case1_entries[band == band_name & 
                               entry_date >= period$start & 
                               entry_date <= period$end]
  
  # Filter to entries where stock is in factor list
  if (nrow(c1_entries) > 0) {
    c1_entries[factor_membership, in_factor := TRUE, 
               on = .(entry_date = date, forecast_id)]
    c1_entries <- c1_entries[in_factor == TRUE]
    c1_entries[, in_factor := NULL]
    c1_entries[, case_type := 1L]
  }
  
  # Filter Case 2 candidates for this band and period
  c2_cands <- case2_candidates[band == band_name & 
                                 entry_date >= period$start & 
                                 entry_date <= period$end]
  
  # Filter to candidates where stock is in factor list
  if (nrow(c2_cands) > 0) {
    c2_cands[factor_membership, in_factor := TRUE, 
             on = .(entry_date = date, forecast_id)]
    c2_cands <- c2_cands[in_factor == TRUE]
    c2_cands[, in_factor := NULL]
    c2_cands[, case_type := 2L]
  }
  
  # Combine Case 1 and Case 2 candidates
  entries <- rbindlist(list(c1_entries, c2_cands), fill = TRUE)
  
  if (nrow(entries) == 0) return(data.table())
  
  # Find exit for each entry based on exit_mode
  if (exit_mode == "baseline") {
    # Use pre-computed baseline exits
    band_exits <- baseline_exits[band == band_name]
    setkey(band_exits, forecast_id, exit_date)
    
    entries[, exit_date := as.Date(NA)]
    entries[, exit_price := NA_real_]
    entries[, exit_reason := ""]
    
    for (i in seq_len(nrow(entries))) {
      fid <- entries$forecast_id[i]
      ed <- entries$entry_date[i]
      
      # First baseline exit after entry
      exits_after <- band_exits[forecast_id == fid & exit_date > ed]
      
      if (nrow(exits_after) > 0) {
        first_exit <- exits_after[which.min(exit_date)]
        entries[i, exit_date := first_exit$exit_date]
        entries[i, exit_price := first_exit$exit_price]
        entries[i, exit_reason := "upper_band"]
      }
    }
    
  } else if (exit_mode == "patience") {
    # Use pre-computed patience exits for this band
    p_exits <- patience_exits[band == band_name]
    
    entries[p_exits, `:=`(exit_date = i.exit_date, 
                          exit_price = i.exit_price,
                          exit_reason = i.exit_reason),
            on = .(forecast_id, entry_date)]
    
  } else if (exit_mode == "native") {
    # Exit when stock drops from factor list
    entries[, exit_date := as.Date(NA)]
    entries[, exit_price := NA_real_]
    entries[, exit_reason := ""]
    
    for (i in seq_len(nrow(entries))) {
      fid <- entries$forecast_id[i]
      ed <- entries$entry_date[i]
      
      # Find first rebalance after entry where stock is NOT in factor list
      future_rb <- period_rb[period_rb > ed]
      
      for (rb in future_rb) {
        in_list <- factor_lists_dt[rebalance_date == rb & forecast_id == fid, .N] > 0
        if (!in_list) {
          entries[i, exit_date := rb]
          entries[i, exit_reason := "factor_exit"]
          break
        }
      }
    }
  }
  
  # Fill missing exits with period end
  entries[is.na(exit_date), `:=`(exit_date = period_end, exit_reason = "period_end")]
  
  # Add exit prices where missing
  entries[is.na(exit_price), exit_price := price_dt[.SD, value, 
                                                      on = .(forecast_id, date = exit_date)]]
  
  # Remove entries with missing data
  entries <- entries[!is.na(entry_price) & !is.na(exit_price)]
  
  if (nrow(entries) == 0) return(data.table())
  
  # Apply MAX_POSITIONS constraint
  setorder(entries, entry_date)
  
  cash <- INITIAL_CAPITAL
  open_positions <- list()
  executed <- list()
  last_sell_date <- list()
  
  for (i in seq_len(nrow(entries))) {
    entry <- entries[i]
    fid <- entry$forecast_id
    entry_d <- entry$entry_date
    
    # Close positions that exit on or before this entry
    for (pk in names(open_positions)) {
      pos <- open_positions[[pk]]
      if (pos$exit_date <= entry_d) {
        proceeds <- pos$shares * pos$exit_price * (1 - TRANSACTION_COST_PCT)
        cash <- cash + proceeds
        last_sell_date[[pos$forecast_id]] <- pos$exit_date
        open_positions[[pk]] <- NULL
      }
    }
    
    # Case 2 qualification check: must have sold this stock within last 1 day
    if (entry$case_type == 2L) {
      lsd <- last_sell_date[[fid]]
      if (is.null(lsd) || lsd < (entry_d - 1)) next
    }
    
    # Check buy_mode - must check actual forecast_ids, not position keys
    if (buy_mode == "single" && length(open_positions) > 0) {
      open_fids <- sapply(open_positions, function(x) x$forecast_id)
      if (fid %in% open_fids) next
    }
    
    # Check MAX_POSITIONS
    n_open <- length(open_positions)
    if (n_open >= MAX_POSITIONS) next
    
    # Position sizing
    position_size <- cash / (MAX_POSITIONS - n_open)
    cost <- position_size * (1 + TRANSACTION_COST_PCT)
    
    if (cost > cash || position_size <= 0) next
    
    shares <- position_size / entry$entry_price
    
    pos_key <- paste0(fid, "_", i)
    open_positions[[pos_key]] <- list(
      forecast_id = fid,
      entry_date = entry_d,
      exit_date = entry$exit_date,
      entry_price = entry$entry_price,
      exit_price = entry$exit_price,
      shares = shares,
      position_value = position_size,
      exit_reason = entry$exit_reason
    )
    
    cash <- cash - cost
    
    executed[[length(executed) + 1]] <- data.table(
      forecast_id = fid,
      entry_date = entry_d,
      exit_date = entry$exit_date,
      entry_price = entry$entry_price,
      exit_price = entry$exit_price,
      shares = shares,
      position_value = position_size,
      exit_reason = entry$exit_reason,
      forced_exit = (entry$exit_reason %in% c("period_end", "forced_180"))
    )
  }
  
  if (length(executed) == 0) return(data.table())
  
  result <- rbindlist(executed)
  # MATCH V2.3: net_return = (proceeds / position_value) - 1
  # where proceeds = shares * exit_price * (1 - cost)
  # and position_value = shares * entry_price (raw, no entry cost)
  result[, net_return := (exit_price * (1 - TRANSACTION_COST_PCT) / entry_price) - 1]
  result[, duration_days := as.numeric(exit_date - entry_date)]
  
  result
}

# ==============================================================================
# BUILD EQUITY CURVE - VECTORIZED (CORRECT STRUCTURE)
# ==============================================================================

build_equity_curve_vectorized <- function(positions_dt, price_dt, all_dates, period) {
  
  period_dates <- all_dates[all_dates >= period$start & all_dates <= period$end]
  n_dates <- length(period_dates)
  
  if (nrow(positions_dt) == 0) {
    return(data.table(
      date = period_dates,
      portfolio_value = rep(INITIAL_CAPITAL, n_dates),
      cash = rep(INITIAL_CAPITAL, n_dates),
      n_open_positions = rep(0L, n_dates)
    ))
  }
  
  date_lookup <- data.table(date = period_dates, date_idx = seq_along(period_dates))
  setkey(date_lookup, date)
  
  positions_dt <- copy(positions_dt)
  positions_dt[, pos_id := .I]
  positions_dt[date_lookup, entry_idx := i.date_idx, on = .(entry_date = date)]
  positions_dt[date_lookup, exit_idx := i.date_idx, on = .(exit_date = date)]
  
  # CRITICAL: Track exit_in_period BEFORE overwriting
  positions_dt[, exit_in_period := !is.na(exit_idx)]
  positions_dt[is.na(exit_idx), exit_idx := n_dates]
  positions_dt <- positions_dt[!is.na(entry_idx)]
  
  if (nrow(positions_dt) == 0) {
    return(data.table(
      date = period_dates,
      portfolio_value = rep(INITIAL_CAPITAL, n_dates),
      cash = rep(INITIAL_CAPITAL, n_dates),
      n_open_positions = rep(0L, n_dates)
    ))
  }
  
  # Entry cash changes
  entry_changes <- positions_dt[, .(
    date_idx = entry_idx,
    cash_change = -position_value * (1 + TRANSACTION_COST_PCT)
  ), by = pos_id]
  
  # Exit cash changes - ONLY for positions that exit WITHIN period
  exit_changes <- positions_dt[exit_in_period == TRUE, .(
    date_idx = exit_idx,
    cash_change = shares * exit_price * (1 - TRANSACTION_COST_PCT)
  ), by = pos_id]
  
  all_changes <- rbindlist(list(entry_changes, exit_changes), fill = TRUE)
  cash_by_day <- all_changes[, .(total_change = sum(cash_change)), by = date_idx]
  setorder(cash_by_day, date_idx)
  
  # Build cash vector
  cash_vec <- rep(INITIAL_CAPITAL, n_dates)
  if (nrow(cash_by_day) > 0) {
    change_full <- rep(0, n_dates)
    change_full[cash_by_day$date_idx] <- cash_by_day$total_change
    cash_vec <- INITIAL_CAPITAL + cumsum(change_full)
  }
  
  # Build market value
  # CLOSED: market value from entry_idx to (exit_idx - 1)
  # OPEN: market value from entry_idx to exit_idx (period end)
  
  closed_pos <- positions_dt[exit_in_period == TRUE & exit_idx > entry_idx]
  open_pos <- positions_dt[exit_in_period == FALSE]
  
  market_value_vec <- rep(0, n_dates)
  
  if (nrow(closed_pos) > 0) {
    closed_dates <- closed_pos[, .(date_idx = entry_idx:(exit_idx - 1L)), by = pos_id]
    if (nrow(closed_dates) > 0) {
      closed_dates <- merge(closed_dates, 
                            positions_dt[, .(pos_id, forecast_id, shares)],
                            by = "pos_id")
      closed_dates[, date := period_dates[date_idx]]
      closed_dates <- merge(closed_dates, 
                            price_dt[, .(forecast_id, date, price = value)],
                            by = c("forecast_id", "date"), all.x = TRUE)
      closed_dates[, mv := shares * price]
      mv_closed <- closed_dates[, .(mv = sum(mv, na.rm = TRUE)), by = date_idx]
      market_value_vec[mv_closed$date_idx] <- mv_closed$mv
    }
  }
  
  if (nrow(open_pos) > 0) {
    open_dates <- open_pos[, .(date_idx = entry_idx:exit_idx), by = pos_id]
    if (nrow(open_dates) > 0) {
      open_dates <- merge(open_dates,
                          positions_dt[, .(pos_id, forecast_id, shares)],
                          by = "pos_id")
      open_dates[, date := period_dates[date_idx]]
      open_dates <- merge(open_dates,
                          price_dt[, .(forecast_id, date, price = value)],
                          by = c("forecast_id", "date"), all.x = TRUE)
      open_dates[, mv := shares * price]
      mv_open <- open_dates[, .(mv = sum(mv, na.rm = TRUE)), by = date_idx]
      for (j in seq_len(nrow(mv_open))) {
        idx <- mv_open$date_idx[j]
        market_value_vec[idx] <- market_value_vec[idx] + mv_open$mv[j]
      }
    }
  }
  
  # Count positions per day
  n_pos_vec <- rep(0L, n_dates)
  for (i in seq_len(nrow(positions_dt))) {
    entry_i <- positions_dt$entry_idx[i]
    exit_i <- positions_dt$exit_idx[i]
    exit_in <- positions_dt$exit_in_period[i]
    
    end_i <- if (exit_in) exit_i - 1L else exit_i
    if (end_i >= entry_i) {
      n_pos_vec[entry_i:end_i] <- n_pos_vec[entry_i:end_i] + 1L
    }
  }
  
  data.table(
    date = period_dates,
    portfolio_value = cash_vec + market_value_vec,
    cash = cash_vec,
    n_open_positions = n_pos_vec
  )
}

# ==============================================================================
# CREATE SUMMARY ROW (Updated with return_per_exposure)
# ==============================================================================

create_summary_row <- function(period_name, factor_name, test_type, band_name,
                                trades_dt, equity_dt, bh_return, native_return = NA) {
  
  n_events <- nrow(trades_dt)
  
  if (n_events == 0 || nrow(equity_dt) == 0) {
    return(data.table(
      period = period_name, factor_strategy = factor_name, test_type = test_type,
      band = band_name, n_events = 0L, total_return = NA_real_,
      annualized_return = NA_real_, win_rate = NA_real_, avg_return_per_event = NA_real_,
      avg_duration_days = NA_real_, sharpe_ratio = NA_real_, sortino_ratio = NA_real_,
      calmar_ratio = NA_real_, volatility = NA_real_, max_drawdown = NA_real_,
      skewness = NA_real_, kurtosis = NA_real_, bh_return = bh_return,
      native_return = native_return, excess_vs_bh = NA_real_, excess_vs_native = NA_real_,
      avg_exposure = NA_real_, return_per_exposure = NA_real_, pct_positive = NA_real_, 
      cagr = NA_real_, native_cagr = NA_real_, bh_cagr = NA_real_, excess_cagr = NA_real_,
      excess_cagr_vs_bh = NA_real_, p_binom = NA_real_, p_wilcox = NA_real_
    ))
  }
  
  final_value <- tail(equity_dt$portfolio_value, 1)
  total_ret <- (final_value / INITIAL_CAPITAL) - 1
  
  n_years <- as.numeric(max(equity_dt$date) - min(equity_dt$date)) / 365.25
  
  cagr_val <- if (n_years > 0) (1 + total_ret)^(1/n_years) - 1 else NA_real_
  native_cagr_val <- if (!is.na(native_return) && n_years > 0) (1 + native_return)^(1/n_years) - 1 else NA_real_
  bh_cagr_val <- if (!is.na(bh_return) && n_years > 0) (1 + bh_return)^(1/n_years) - 1 else NA_real_
  
  wins <- sum(trades_dt$net_return > 0)
  win_rate <- wins / n_events
  
  avg_exposure <- mean(1 - (equity_dt$cash / equity_dt$portfolio_value), na.rm = TRUE)
  
  # Calculate excess return and return per exposure
  excess_vs_bh <- total_ret - bh_return
  return_per_exposure <- if (!is.na(avg_exposure) && avg_exposure > 0) {
    excess_vs_bh / avg_exposure
  } else {
    NA_real_
  }
  
  p_binom_val <- tryCatch(
    binom.test(wins, n_events, p = 0.5, alternative = "greater")$p.value,
    error = function(e) NA_real_
  )
  
  p_wilcox_val <- tryCatch({
    if (n_events >= 3) wilcox.test(trades_dt$net_return, mu = 0, alternative = "greater")$p.value
    else NA_real_
  }, error = function(e) NA_real_)
  
  max_dd <- calc_max_drawdown(equity_dt$portfolio_value)
  calmar_val <- if (!is.na(cagr_val) && !is.na(max_dd) && abs(max_dd) > 0.001) cagr_val / abs(max_dd) else NA_real_
  
  data.table(
    period = period_name, factor_strategy = factor_name, test_type = test_type,
    band = band_name, n_events = n_events, total_return = total_ret,
    annualized_return = cagr_val, win_rate = win_rate,
    avg_return_per_event = mean(trades_dt$net_return),
    avg_duration_days = mean(trades_dt$duration_days),
    sharpe_ratio = calc_sharpe(equity_dt$portfolio_value),
    sortino_ratio = calc_sortino(equity_dt$portfolio_value),
    calmar_ratio = calmar_val,
    volatility = calc_volatility_metric(equity_dt$portfolio_value),
    max_drawdown = max_dd,
    skewness = calc_skewness(equity_dt$portfolio_value),
    kurtosis = calc_kurtosis(equity_dt$portfolio_value),
    bh_return = bh_return, native_return = native_return,
    excess_vs_bh = excess_vs_bh,
    excess_vs_native = if (is.na(native_return)) NA_real_ else total_ret - native_return,
    avg_exposure = avg_exposure, 
    return_per_exposure = return_per_exposure,
    pct_positive = win_rate,
    cagr = cagr_val, native_cagr = native_cagr_val, bh_cagr = bh_cagr_val,
    excess_cagr = if (!is.na(cagr_val) && !is.na(native_cagr_val)) cagr_val - native_cagr_val else NA_real_,
    excess_cagr_vs_bh = if (!is.na(cagr_val) && !is.na(bh_cagr_val)) cagr_val - bh_cagr_val else NA_real_,
    p_binom = p_binom_val, p_wilcox = p_wilcox_val
  )
}

# ==============================================================================
# BUY AND HOLD
# ==============================================================================

calc_buy_hold <- function(price_dt, period) {
  pd <- price_dt[date >= period$start & date <= period$end]
  if (nrow(pd) == 0) return(NA_real_)
  
  stock_endpoints <- pd[, .(
    first_price = value[which.min(date)],
    last_price = value[which.max(date)]
  ), by = forecast_id]
  
  stock_endpoints <- stock_endpoints[!is.na(first_price) & !is.na(last_price) & first_price > 0]
  
  n_stocks <- nrow(stock_endpoints)
  if (n_stocks == 0) return(NA_real_)
  
  per_stock <- INITIAL_CAPITAL / n_stocks
  total_end <- sum((stock_endpoints$last_price / stock_endpoints$first_price) * per_stock, na.rm = TRUE)
  
  (total_end / INITIAL_CAPITAL) - 1
}

# ==============================================================================
# EXCEL OUTPUT
# ==============================================================================

write_formatted_excel <- function(results_list, filepath) {
  wb <- createWorkbook()
  
  header_style <- createStyle(fontColour = "#FFFFFF", fgFill = "#4472C4",
                               halign = "center", textDecoration = "bold")
  pct_style <- createStyle(numFmt = "0.0%")
  pct4_style <- createStyle(numFmt = "0.0000%")
  ratio_style <- createStyle(numFmt = "0.000")
  pval_style <- createStyle(numFmt = "0.00E+00")
  
  pct_cols <- c("total_return", "annualized_return", "win_rate", "volatility",
                "max_drawdown", "bh_return", "native_return", "excess_vs_bh",
                "excess_vs_native", "avg_exposure", "return_per_exposure", 
                "pct_positive", "cagr", "native_cagr", "bh_cagr", "excess_cagr", 
                "excess_cagr_vs_bh")
  
  for (sheet_name in names(results_list)) {
    df <- results_list[[sheet_name]]
    if (nrow(df) == 0) next
    
    addWorksheet(wb, sheet_name)
    writeData(wb, sheet_name, df, headerStyle = header_style)
    
    for (col_name in pct_cols) {
      col_idx <- which(names(df) == col_name)
      if (length(col_idx) > 0) {
        addStyle(wb, sheet_name, pct_style, rows = 2:(nrow(df)+1), cols = col_idx, gridExpand = TRUE)
      }
    }
    
    col_idx <- which(names(df) == "avg_return_per_event")
    if (length(col_idx) > 0) {
      addStyle(wb, sheet_name, pct4_style, rows = 2:(nrow(df)+1), cols = col_idx, gridExpand = TRUE)
    }
    
    for (col_name in c("sharpe_ratio", "sortino_ratio", "calmar_ratio", "skewness", "kurtosis")) {
      col_idx <- which(names(df) == col_name)
      if (length(col_idx) > 0) {
        addStyle(wb, sheet_name, ratio_style, rows = 2:(nrow(df)+1), cols = col_idx, gridExpand = TRUE)
      }
    }
    
    for (col_name in c("p_binom", "p_wilcox")) {
      col_idx <- which(names(df) == col_name)
      if (length(col_idx) > 0) {
        addStyle(wb, sheet_name, pval_style, rows = 2:(nrow(df)+1), cols = col_idx, gridExpand = TRUE)
      }
    }
    
    setColWidths(wb, sheet_name, cols = 1:ncol(df), widths = "auto")
  }
  
  saveWorkbook(wb, filepath, overwrite = TRUE)
}

# ==============================================================================
# MAIN EXECUTION
# ==============================================================================

cat(sprintf("Strategy: %s\n", STRATEGY_NAME))
cat(sprintf("Refit Cadence: %s\n", REFIT_CADENCE))
cat(sprintf("Factors: %d\n", length(FACTORS)))
cat("--------------------------------------------------------------------------------\n")

# Load price data - NO FILTERING by hard-coded universe
cat("Loading price data...\n")
price_dt <- fread(INPUT_FILE_PRICES)
price_dt[, date := as.Date(date, format = "%m/%d/%y")]
setorder(price_dt, forecast_id, date)

# DERIVE UNIVERSE FROM INPUT FILE
UNIVERSE <- unique(price_dt$forecast_id)
cat(sprintf("  %d rows, %d stocks (derived from input)\n", nrow(price_dt), length(UNIVERSE)))

all_dates <- sort(unique(price_dt$date))

# Create price vectors for factor calculations
cat("Creating price vectors...\n")
price_list <- list()
for (tk in UNIVERSE) {
  tk_dt <- price_dt[forecast_id == tk]
  prices_vec <- rep(NA_real_, length(all_dates))
  match_idx <- match(tk_dt$date, all_dates)
  prices_vec[match_idx] <- tk_dt$value
  price_list[[tk]] <- prices_vec
}

# Market returns
cat("Calculating market returns...\n")
market_prices <- price_dt[, .(avg_price = mean(value, na.rm = TRUE)), by = date]
setorder(market_prices, date)
market_rets <- c(NA_real_, diff(log(market_prices$avg_price)))

# Load forecast data - filter to stocks present in price data
cat("Loading forecast data...\n")
forecast_dt <- fread(INPUT_FILE_FORECASTS)
forecast_dt[, date := as.Date(date, format = "%m/%d/%y")]
forecast_dt <- forecast_dt[forecast_id %in% UNIVERSE]
forecast_dt <- forecast_dt[fv_mean_smape_c >= 5]
setorder(forecast_dt, forecast_id, date)
cat(sprintf("  %d rows after filter\n", nrow(forecast_dt)))

# Add prev_below columns
forecast_dt[, `:=`(
  prev_below_ci85 = shift(fifelse(value < ci85_low, 1L, 0L), fill = 0L),
  prev_below_ci90 = shift(fifelse(value < ci90_low, 1L, 0L), fill = 0L),
  prev_below_ci95 = shift(fifelse(value < ci95_low, 1L, 0L), fill = 0L)
), by = forecast_id]

# ==============================================================================
# ONE-TIME PRE-COMPUTATION (OUTSIDE ANY LOOP)
# ==============================================================================

cat("\n================================================================================\n")
cat("PRE-COMPUTING ALL SIGNALS (ONE-TIME)\n")
cat("================================================================================\n")

# 1. Factor lists for all rebalance dates (now uses UNIVERSE from input)
all_factor_lists <- precompute_all_factor_lists(price_list, all_dates, market_rets, UNIVERSE)
cat(sprintf("  Factor lists: %d entries\n", nrow(all_factor_lists)))

# 2. Case 1 entries for all bands
all_case1_entries <- precompute_all_case1_entries(forecast_dt, price_dt)
cat(sprintf("  Case 1 entries: %d total\n", nrow(all_case1_entries)))

# 3. Case 2 candidates for all bands
all_case2_candidates <- precompute_all_case2_candidates(forecast_dt, price_dt)
cat(sprintf("  Case 2 candidates: %d total\n", nrow(all_case2_candidates)))

# 4. Baseline exits for all bands
all_baseline_exits <- precompute_all_baseline_exits(forecast_dt, price_dt)
cat(sprintf("  Baseline exits: %d total\n", nrow(all_baseline_exits)))

# 5. Patience exits (pre-compute for each band)
#    Must include BOTH Case 1 and Case 2 entries
cat("  Pre-computing patience exits (Case 1 + Case 2)...\n")
all_entries_combined <- rbindlist(list(all_case1_entries, all_case2_candidates), fill = TRUE)
cat(sprintf("    Combined entries: %d total\n", nrow(all_entries_combined)))

all_patience_exits <- list()
for (band in BANDS) {
  p_exits <- precompute_patience_exits(forecast_dt, price_dt, all_entries_combined, band)
  p_exits[, band := band$name]
  all_patience_exits[[band$name]] <- p_exits
  cat(sprintf("    %s: %d entries\n", band$name, nrow(p_exits)))
}
all_patience_exits <- rbindlist(all_patience_exits)

cat("================================================================================\n\n")

# ==============================================================================
# MAIN LOOP - ONLY OVER REBALANCE FREQUENCIES
# ==============================================================================

for (REBALANCE_FREQ in REBALANCE_FREQS) {
  
  cat("================================================================================\n")
  cat(sprintf("REBALANCE FREQUENCY: %s\n", toupper(REBALANCE_FREQ)))
  cat("================================================================================\n")
  
  OUTPUT_DIR <- sprintf("output_%s_%s_RB%s", STRATEGY_NAME, REFIT_CADENCE, 
                         toupper(substr(REBALANCE_FREQ, 1, 1)))
  
  if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)
  
  rebalance_dates <- get_rebalance_dates(all_dates, REBALANCE_FREQ)
  cat(sprintf("Output: %s\n", OUTPUT_DIR))
  cat(sprintf("Rebalance dates: %d\n\n", length(rebalance_dates)))
  
  all_events <- NULL
  all_equity <- NULL
  all_summaries <- list()
  
  for (period in PERIODS) {
    cat(sprintf("=== PERIOD: %s (%s) ===\n", period$name, period$label))
    
    bh_ret <- calc_buy_hold(price_dt, period)
    cat(sprintf("  B&H: %.2f%%\n", bh_ret * 100))
    
    period_rows <- list()
    
    for (factor_def in FACTORS) {
      cat(sprintf("  FACTOR: %s\n", factor_def$name))
      t0 <- Sys.time()
      
      # Filter factor lists for this factor
      factor_lists_this <- all_factor_lists[factor_name == factor_def$name & 
                                              rebalance_date %in% rebalance_dates]
      
      # NATIVE BACKTEST
      cat("    native... ")
      native_trades <- generate_native_trades_precomputed(
        factor_lists_this, price_dt, rebalance_dates, period
      )
      
      native_equity <- build_equity_curve_vectorized(native_trades, price_dt, all_dates, period)
      
      native_ret <- if (nrow(native_equity) > 0) {
        (tail(native_equity$portfolio_value, 1) / INITIAL_CAPITAL) - 1
      } else NA_real_
      
      row_nat <- create_summary_row(period$name, factor_def$name, "native", NA,
                                     native_trades, native_equity, bh_ret, native_ret)
      period_rows[[paste0(factor_def$name, "_native")]] <- row_nat
      
      # Accumulate events and equity with metadata
      if (nrow(native_trades) > 0) {
        ev <- copy(native_trades)
        ev[, `:=`(period = period$name, factor_strategy = factor_def$name,
                  test_type = "native", band = NA_character_)]
        all_events <- rbindlist(list(all_events, ev), fill = TRUE)
      }
      if (nrow(native_equity) > 0) {
        eq <- copy(native_equity)
        eq[, `:=`(period = period$name, factor_strategy = factor_def$name,
                  test_type = "native", band = NA_character_)]
        all_equity <- rbindlist(list(all_equity, eq), fill = TRUE)
      }
      
      cat(sprintf("%d events, %.2f%%\n", nrow(native_trades), native_ret * 100))
      
      # TSF TESTS
      for (band in BANDS) {
        cat(sprintf("    %s:\n", band$name))
        
        # Expand factor membership to all dates
        factor_membership <- expand_factor_membership(
          factor_lists_this, rebalance_dates, all_dates, period
        )
        
        for (tsf_cfg in TSF_CONFIGS) {
          cat(sprintf("      %s... ", tsf_cfg$name))
          
          tsf_trades <- generate_tsf_trades_precomputed(
            all_case1_entries, all_case2_candidates,
            all_baseline_exits, all_patience_exits,
            factor_membership, factor_lists_this, price_dt,
            rebalance_dates, period, band, tsf_cfg
          )
          
          tsf_equity <- build_equity_curve_vectorized(tsf_trades, price_dt, all_dates, period)
          
          row <- create_summary_row(period$name, factor_def$name, tsf_cfg$name,
                                     band$name, tsf_trades, tsf_equity, bh_ret, native_ret)
          period_rows[[paste0(factor_def$name, "_", band$name, "_", tsf_cfg$name)]] <- row
          
          # Accumulate events and equity with metadata
          if (nrow(tsf_trades) > 0) {
            ev <- copy(tsf_trades)
            ev[, `:=`(period = period$name, factor_strategy = factor_def$name,
                      test_type = tsf_cfg$name, band = band$name)]
            all_events <- rbindlist(list(all_events, ev), fill = TRUE)
          }
          if (nrow(tsf_equity) > 0) {
            eq <- copy(tsf_equity)
            eq[, `:=`(period = period$name, factor_strategy = factor_def$name,
                      test_type = tsf_cfg$name, band = band$name)]
            all_equity <- rbindlist(list(all_equity, eq), fill = TRUE)
          }
          
          tsf_ret <- if (!is.na(row$total_return)) row$total_return else 0
          cat(sprintf("%d events, %.2f%%\n", nrow(tsf_trades), tsf_ret * 100))
        }
      }
      
      cat(sprintf("    %.1f sec\n\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
      
      # Intermediate save after each factor
      factor_rows_dt <- rbindlist(period_rows, fill = TRUE)
      int_fp <- file.path(OUTPUT_DIR, sprintf("INTERMEDIATE_%s_%s_%s_%s_RB%s.csv",
                                                STRATEGY_NAME, REFIT_CADENCE, period$name,
                                                factor_def$name, toupper(substr(REBALANCE_FREQ, 1, 1))))
      fwrite(factor_rows_dt, int_fp)
    }
    
    all_summaries[[period$name]] <- rbindlist(period_rows, fill = TRUE)
    
    # Period complete save
    period_fp <- file.path(OUTPUT_DIR, sprintf("PERIOD_COMPLETE_%s_%s_%s_RB%s.csv",
                                                 STRATEGY_NAME, REFIT_CADENCE, period$name,
                                                 toupper(substr(REBALANCE_FREQ, 1, 1))))
    fwrite(all_summaries[[period$name]], period_fp)
  }
  
  # Save outputs
  out_prefix <- sprintf("%s_%s_RB%s", STRATEGY_NAME, REFIT_CADENCE,
                         toupper(substr(REBALANCE_FREQ, 1, 1)))
  
  xlsx_fp <- file.path(OUTPUT_DIR, paste0(out_prefix, "_NET.xlsx"))
  write_formatted_excel(all_summaries, xlsx_fp)
  cat(sprintf("Summary: %s\n", xlsx_fp))
  
  # Save events and equity
  events_fp <- file.path(OUTPUT_DIR, paste0(out_prefix, "_EVENTS.csv"))
  fwrite(all_events, events_fp)
  
  equity_fp <- file.path(OUTPUT_DIR, paste0(out_prefix, "_EQUITY.csv"))
  fwrite(all_equity, equity_fp)
  
  cat(sprintf("Events:  %s (%d rows)\n", events_fp, nrow(all_events)))
  cat(sprintf("Equity:  %s (%d rows)\n", equity_fp, nrow(all_equity)))
}

cat("\n================================================================================\n")
cat("COMPLETE\n")
cat("================================================================================\n")
