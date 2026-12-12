#1.If the portfolio contains a newly listed stock then to account for their usual less volatility and tight trading ranges
#  the model assumes a daily volatility floor of 1.25% or 0.025 
#2.Stocks with only 60-249 days of trading data may have earning jumps and circuit hits with may inflate the volatility to 
#  reduce this model uses empirical bayes shrinkage n/(n+k) where k=120 (assumed)
#3.To reduce the peer bias if compared with peer  and understated risk if compared with index the model uses 50/50 blend
#4.The above assumptions are non existent if the overall input portfolio has more than 500 days of data

# 1. Install and Load Required Packages
rm(list = ls())
packages <- c("quantmod", "rugarch", "MASS", "PerformanceAnalytics", "ggplot2","knitr", "scales", "jsonlite","Matrix")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])

library(quantmod)
library(rugarch)
library(MASS)
library(PerformanceAnalytics)
library(ggplot2)
library(jsonlite)
library(Matrix)
library(knitr)
library(scales)

set.seed(42) # Ensure reproducibility

# 2. Fetch 5 Years of Historical Data from NSE via Yahoo Finance
# ==============================================================================
# 2. SMART INDIAN (NSE) STOCK SEARCH & DATA FETCH
# ==============================================================================
if (!require("jsonlite")) install.packages("jsonlite")
library(jsonlite)

resolve_nse_ticker <- function(user_query) {
  clean_q <- trimws(user_query)
  base_sym <- gsub("\\.(NS|BO)$", "", toupper(gsub("\\s+", "", clean_q)))
  
  # 1. Fast path: Check NSE (.NS) first, then BSE (.BO) for cross-listed stocks like NSE.BO
  for (suffix in c(".NS", ".BO")) {
    direct_tk <- paste0(base_sym, suffix)
    direct_test <- suppressWarnings(tryCatch(
      getSymbols(direct_tk, src = "yahoo", from = Sys.Date() - 15, to = Sys.Date(), auto.assign = FALSE),
      error = function(e) NULL
    ))
    if (!is.null(direct_test) && nrow(direct_test) > 0) {
      if (suffix == ".BO") {
        message(sprintf("  [BSE-Listed] '%s' resolved to %s (cross-listed on BSE)", clean_q, direct_tk))
      }
      return(list(symbol = base_sym, ticker = direct_tk, name = base_sym))
    }
  }
  
  # 2. Fuzzy Company Name Search via Yahoo Finance Autocomplete (.NS prioritized, .BO fallback)
  encoded_q  <- URLencode(clean_q, reserved = TRUE)
  sub_domain <- paste0("query1", ".", "finance", ".")
  base_host  <- paste0("https://", sub_domain, "yahoo.com")
  full_url   <- paste0(base_host, "/v1/finance/search?q=", encoded_q, "&quotesCount=10&newsCount=0")
  
  res <- tryCatch({
    con <- url(full_url, headers = c("User-Agent" = "Mozilla/5.0"))
    on.exit(close(con))
    fromJSON(paste(readLines(con, warn = FALSE), collapse = ""))
  }, error = function(e) NULL)
  
  if (!is.null(res$quotes) && length(res$quotes) > 0 && nrow(res$quotes) > 0) {
    quotes <- res$quotes
    ind_hits <- quotes[grepl("\\.(NS|BO)$", quotes$symbol) | quotes$exchange %in% c("NSI", "BOM"), ]
    
    if (nrow(ind_hits) > 0) {
      # Prioritize .NS over .BO if both exist
      ns_hits  <- ind_hits[grepl("\\.NS$", ind_hits$symbol), ]
      best_row <- if (nrow(ns_hits) > 0) ns_hits[1, ] else ind_hits[1, ]
      
      best_tk   <- best_row$symbol
      best_sym  <- gsub("\\.(NS|BO)$", "", best_tk)
      best_name <- ifelse(!is.null(best_row$shortname) && !is.na(best_row$shortname), 
                          best_row$shortname, best_sym)
      
      message(sprintf("  [Auto-Matched] '%s' -> %s (%s)", clean_q, best_tk, best_name))
      return(list(symbol = best_sym, ticker = best_tk, name = best_name))
    }
  }
  
  stop(paste0("No matching Indian stock found for '", clean_q, "'. Please check spelling and try again."), call. = FALSE)
}


# ==============================================================================
# UPDATED SECTION 2B: CUSTOM LOOKBACK PERIOD + SMART NSE & NIFTY 50 FETCH
# ==============================================================================
get_nse_portfolio_data <- function() {
  cat("\n================ SMART INDIAN PORTFOLIO SEARCH (NSE) ================\n")
  cat("Enter NSE stock symbols OR company names separated by commas.\n")
  cat("Examples: 'RELIANCE, tata motors, hdfc bank, gold bees'\n")
  flush.console()
  
  # 1. Mandatory Stock Search (Max 3 attempts)
  attempts <- 0
  repeat {
    raw_input <- readline(prompt = "Enter Stocks (min 2): ")
    user_queries <- trimws(unlist(strsplit(raw_input, ",")))
    user_queries <- user_queries[user_queries != ""]
    
    if (length(user_queries) >= 2) break
    
    attempts <- attempts + 1
    if (attempts >= 3) {
      stop("please rerun for seamless calculations of risk", call. = FALSE)
    }
    cat(sprintf("Please enter at least 2 NSE stocks or company names (%d/3 attempts used).\n", attempts))
    flush.console()
  }
  
  # 2. Custom Historical Lookback Period (Min 1 year for GARCH convergence)
  yr_attempts <- 0
  repeat {
    yr_raw   <- readline(prompt = "Enter Historical Lookback Period in Years (min 1, max 20) [Press Enter for 5]: ")
    yr_clean <- trimws(yr_raw)
    
    if (yr_clean == "") {
      lookback_years <- 5
      break
    }
    
    yr_num <- suppressWarnings(as.numeric(yr_clean))
    if (!is.na(yr_num) && yr_num >= 1 && yr_num <= 20) {
      lookback_years <- yr_num
      break
    }
    
    yr_attempts <- yr_attempts + 1
    if (yr_attempts >= 3) {
      stop("please rerun for seamless calculations of risk", call. = FALSE)
    }
    cat(sprintf("Invalid period. Enter a number between 1 and 20 years (%d/3 attempts used).\n", yr_attempts))
    flush.console()
  }
  
  message(sprintf("\nResolving NSE tickers & downloading %.1f-year historical data (including NIFTY 50 benchmark)...", lookback_years))
  end_date   <- Sys.Date()
  start_date <- end_date - round(lookback_years * 365.25)
  
  # Download NIFTY 50 (^NSEI) Benchmark for Beta Calculations
  nifty_data <- tryCatch(
    getSymbols("^NSEI", src = "yahoo", from = start_date, to = end_date, auto.assign = FALSE),
    error = function(e) NULL
  )
  if (is.null(nifty_data) || nrow(nifty_data) < 200) {
    stop("Could not download sufficient NIFTY 50 (^NSEI) benchmark data for the selected period.")
  }
  
  price_list    <- list()
  final_symbols <- character()
  proxy_records <- list()
  beta_overrides <- list()
  
  for (q in user_queries) {
    resolved <- resolve_nse_ticker(q)
    sym <- resolved$symbol
    tk  <- resolved$ticker
    
    if (sym %in% final_symbols) {
      warning(paste("Skipping duplicate stock:", sym))
      next
    }
    
    stock_data <- tryCatch(
      getSymbols(tk, src = "yahoo", from = start_date, to = end_date, auto.assign = FALSE),
      error = function(e) NULL
    )
    
    # Tier 3 Guardrail: Ultra-new IPO (< 30 days) or unlisted -> Proxy for GARCH/EWMA, True Beta for Display
    if (is.null(stock_data) || nrow(stock_data) < 30) {
      live_days <- ifelse(is.null(stock_data), 0, nrow(stock_data))
      cat(sprintf("\n  [Short History] '%s' has %d trading days on NSE (< 30 days required for volatility).\n", sym, live_days))
      flush.console()
      
      # 1. Compute True Live Beta if at least 10 live trading days exist
      if (live_days >= 10) {
        live_ret  <- Return.calculate(Ad(stock_data), method = "log")[-1, ]
        nifty_ret <- Return.calculate(Ad(nifty_data), method = "log")[-1, ]
        aligned_b <- na.omit(merge(live_ret, nifty_ret))
        true_beta <- as.numeric(cov(aligned_b[, 1], aligned_b[, 2]) / var(aligned_b[, 2]))
        beta_overrides[[sym]] <- true_beta
        message(sprintf("  [True Live Beta] Computed %.2f directly from %s's %d live NSE trading days.", true_beta, sym, live_days))
      } else {
        # 2. Try fetching reported Beta from Yahoo Finance quoteSummary
        fetched_beta <- tryCatch({
          q_url <- sprintf("https://yahoo.com", tk)
          con   <- url(q_url, headers = c("User-Agent" = "Mozilla/5.0"))
          on.exit(close(con))
          q_json <- fromJSON(paste(readLines(con, warn = FALSE), collapse = ""))
          as.numeric(q_json$quoteSummary$result$defaultKeyStatistics$beta$raw)
        }, error = function(e) NA)
        
        if (!is.na(fetched_beta) && fetched_beta > 0) {
          beta_overrides[[sym]] <- fetched_beta
          message(sprintf("  [Fetched Beta] Retrieved reported Beta = %.2f for %s.", fetched_beta, sym))
        } else {
          b_in <- readline(prompt = sprintf("  Enter known/target Beta for %s [Press Enter to use Proxy's Beta]: ", sym))
          b_val <- suppressWarnings(as.numeric(trimws(b_in)))
          if (!is.na(b_val)) {
            beta_overrides[[sym]] <- b_val
            message(sprintf("  [Custom Beta] Locked realistic Beta = %.2f for %s.", b_val, sym))
          }
        }
      }
      
      # 3. Fetch Proxy purely for GARCH / EWMA VaR & ES modeling
      proxy_q   <- readline(prompt = sprintf("  Enter listed NSE peer/proxy for %s's VaR/ES volatility (e.g., BHARTIARTL, BSE): ", sym))
      proxy_res <- resolve_nse_ticker(proxy_q)
      stock_data <- getSymbols(proxy_res$ticker, src = "yahoo", from = start_date, to = end_date, auto.assign = FALSE)
      message(sprintf("  [Volatility Proxy] %s VaR/ES modeled using %s (%d days)", sym, proxy_res$symbol, nrow(stock_data)))
      proxy_records[[sym]] <- proxy_res$ticker
    } else if (nrow(stock_data) < 500) {
      message(sprintf("  [Recent IPO] %-10s (%d trading days -> EWMA Volatility Fallback)", sym, nrow(stock_data)))
    } else {
      message(sprintf("  [OK]         %-10s (%d trading days -> Full GARCH + EWMA)", sym, nrow(stock_data)))
    }
    
    price_list[[sym]] <- Ad(stock_data)
    final_symbols     <- c(final_symbols, sym)
  }
  
  if (length(final_symbols) < 2) {
    stop("At least 2 unique valid NSE stocks are required.")
  }
  
  # Merge WITHOUT truncating mature stocks' history (keep NAs prior to IPO listing dates)
  all_merged <- do.call(merge, c(price_list, list(Ad(nifty_data))))
  colnames(all_merged) <- c(final_symbols, "NIFTY50")
  
  all_merged   <- all_merged[!is.na(all_merged$NIFTY50), ]
  stock_prices <- all_merged[, final_symbols, drop = FALSE]
  nifty_prices <- all_merged[, "NIFTY50", drop = FALSE]
  
  message(sprintf("Aligned dataset ready: %d total trading days across %d assets + NIFTY 50.\n", 
                  nrow(stock_prices), ncol(stock_prices)))
  
  return(list(
    prices = stock_prices,
    market = nifty_prices,
    years  = lookback_years,
    proxies = proxy_records,
    beta_overrides = beta_overrides
  ))
}

# Fetch Data Bundle & Compute Pairwise Log Returns + Individual Stock Betas
data_bundle    <- get_nse_portfolio_data()
prices         <- data_bundle$prices
market_prices  <- data_bundle$market
lookback_years <- data_bundle$years

returns     <- Return.calculate(prices, method = "log")[-1, ]
mkt_returns <- Return.calculate(market_prices, method = "log")[-1, ]

ret_mat  <- as.matrix(returns)
mkt_vec  <- as.numeric(mkt_returns)
n_days   <- nrow(ret_mat)
n_assets <- ncol(ret_mat)

# Pairwise Individual Stock Betas vs. NIFTY 50 (uses each stock's listed days)
stock_betas <- apply(ret_mat, 2, function(r_i) {
  valid <- !is.na(r_i) & !is.na(mkt_vec)
  cov(r_i[valid], mkt_vec[valid]) / var(mkt_vec[valid])
})
# Restore True Stock Beta for proxied stocks so Portfolio Beta isn't distorted by proxy
if (length(data_bundle$beta_overrides) > 0) {
  for (sym in names(data_bundle$beta_overrides)) {
    if (sym %in% names(stock_betas)) {
      stock_betas[sym] <- data_bundle$beta_overrides[[sym]]
    }
  }
}

# ==============================================================================
# UPDATED SECTION 3: INVESTED vs. CURRENT VALUE + BETA TABLE
# ==============================================================================
get_user_portfolio <- function(asset_names, asset_betas) {
  cat("\n--- PORTFOLIO HOLDINGS CONFIGURATION ---\n")
  cat("Enter your Invested Amount (Cost) and Current Market Value (INR) for each stock:\n")
  flush.console()
  
  invested_vals <- numeric(length(asset_names))
  current_vals  <- numeric(length(asset_names))
  
  for (i in seq_along(asset_names)) {
    cat(sprintf("\n[%d/%d] %s (Beta: %.2f):\n", i, length(asset_names), asset_names[i], asset_betas[i]))
    flush.console()
    
    # 1. Enter Invested Amount (Max 3 attempts)
    inv_attempts <- 0
    repeat {
      inv_raw   <- readline(prompt = "  Invested Amount (INR): ")
      inv_clean <- gsub("[,\\s₹]", "", inv_raw)
      
      if (inv_clean == "") {
        inv_attempts <- inv_attempts + 1
        if (inv_attempts >= 3) {
          stop("please rerun for seamless calculations of risk", call. = FALSE)
        }
        cat(sprintf("  Please enter your invested amount (%d/3 attempts used).\n", inv_attempts))
        flush.console()
        next
      }
      
      inv_num <- suppressWarnings(as.numeric(inv_clean))
      if (!is.na(inv_num) && inv_num >= 0) {
        invested_vals[i] <- inv_num
        break
      }
      
      inv_attempts <- inv_attempts + 1
      if (inv_attempts >= 3) {
        stop("please rerun for seamless calculations of risk", call. = FALSE)
      }
      cat(sprintf("  Invalid amount. Please enter a valid non-negative number (%d/3 attempts used).\n", inv_attempts))
      flush.console()
    }
    
    # 2. Enter Current Market Value (Press Enter once = same as Invested; 3 invalid attempts = stop)
    cur_attempts <- 0
    repeat {
      cur_raw   <- readline(prompt = "  Current Market Value (INR) [Press Enter if same as Invested]: ")
      cur_clean <- gsub("[,\\s₹]", "", cur_raw)
      
      if (cur_clean == "") {
        current_vals[i] <- invested_vals[i]
        break
      }
      
      cur_num <- suppressWarnings(as.numeric(cur_clean))
      if (!is.na(cur_num) && cur_num >= 0) {
        current_vals[i] <- cur_num
        break
      }
      
      cur_attempts <- cur_attempts + 1
      if (cur_attempts >= 3) {
        stop("please rerun for seamless calculations of risk", call. = FALSE)
      }
      cat(sprintf("  Invalid amount. Please enter a valid non-negative number (%d/3 attempts used).\n", cur_attempts))
      flush.console()
    }
  }
  
  total_invested <- sum(invested_vals)
  total_current  <- sum(current_vals)
  
  if (total_current <= 0) {
    stop("please rerun for seamless calculations of risk", call. = FALSE)
  }
  
  # Ask Risk Horizon (1 Day = Parametric | >1 Day = Recursive Monte Carlo)
  hz_attempts <- 0
  repeat {
    hz_raw   <- readline(prompt = "\nEnter Risk Horizon in Days (1 = Parametric, >1 = Monte Carlo e.g. 10) [Press Enter for 1]: ")
    hz_clean <- trimws(hz_raw)
    if (hz_clean == "") { horizon_days <- 1; break }
    hz_num <- suppressWarnings(as.integer(hz_clean))
    if (!is.na(hz_num) && hz_num >= 1 && hz_num <= 60 && as.numeric(hz_clean) == hz_num) {
      horizon_days <- hz_num; break
    }
    hz_attempts <- hz_attempts + 1
    if (hz_attempts >= 3) stop("please rerun for seamless calculations of risk", call. = FALSE)
    cat(sprintf("Invalid horizon. Enter a whole number 1-60 (%d/3 attempts used).\n", hz_attempts))
    flush.console()
  }
  
  
  # Calculate Unrealized P&L, Risk Weights, and Weighted Portfolio Beta
  unrealized_pnl <- current_vals - invested_vals
  pnl_pct        <- ifelse(invested_vals > 0, (unrealized_pnl / invested_vals) * 100, 0)
  calc_weights   <- current_vals / total_current
  pct_weights    <- calc_weights * 100
  port_beta      <- sum(calc_weights * asset_betas)
  
  # Build Holdings Table with Individual Stock Betas
  holdings_table <- data.frame(
    Stock_Symbol  = asset_names,
    Invested_INR  = formatC(round(invested_vals, 0), format = "d", big.mark = ","),
    Current_INR   = formatC(round(current_vals, 0),  format = "d", big.mark = ","),
    Unrealized_PL = paste0(
      ifelse(unrealized_pnl >= 0, "+₹", "-₹"),
      formatC(abs(round(unrealized_pnl, 0)), format = "d", big.mark = ","),
      sprintf(" (%.1f%%)", pnl_pct)
    ),
    Weight_Pct    = paste0(round(pct_weights, 2), "%"),
    Stock_Beta    = sprintf("%.2f", asset_betas)
  )
  colnames(holdings_table) <- c("NSE Stock", "Invested (INR)", "Current Value (INR)", 
                                "Unrealized P&L", "Risk Weight (%)", "Stock Beta")
  
  total_pnl     <- total_current - total_invested
  total_pnl_pct <- ifelse(total_invested > 0, (total_pnl / total_invested) * 100, 0)
  
  cat(sprintf("\n\033[1;32m==================== PORTFOLIO HOLDINGS, WEIGHTS & BETA (%g-YR) ====================\033[0m\n", lookback_years))
  print(knitr::kable(holdings_table, format = "simple", align = "lrrrrr"))
  cat("------------------------------------------------------------------------------------\n")
  cat(sprintf("Total Invested: ₹%s | Current Value (V0): ₹%s | Net P&L: %s₹%s (%.2f%%) | Portfolio Beta: %.2f\n",
              formatC(round(total_invested, 0), format = "d", big.mark = ","),
              formatC(round(total_current, 0),  format = "d", big.mark = ","),
              ifelse(total_pnl >= 0, "+", "-"),
              formatC(abs(round(total_pnl, 0)), format = "d", big.mark = ","),
              total_pnl_pct,
              port_beta))
  cat("====================================================================================\n\n")
  flush.console()
  
  return(list(
    V0        = total_current,
    invested  = total_invested,
    weights   = calc_weights,
    port_beta = port_beta,
    label     = paste0(asset_names, ": ", round(pct_weights, 1), "%", collapse = " | "),
    horizon   = horizon_days
  ))
}

# Run the function
port_config  <- get_user_portfolio(colnames(prices),stock_betas)
V0           <- port_config$V0
weights      <- port_config$weights
port_beta    <- port_config$port_beta
horizon_days <- port_config$horizon
weight_label <- port_config$label

n_sims <- 50000
alpha  <- 0.01

# ==============================================================================
# 4. HYBRID RISK ENGINE: CLOSED-FORM PARAMETRIC (1-DAY) vs. RECURSIVE MC (>1-DAY)
# ==============================================================================
alpha  <- 0.01
lambda <- 0.94

# A. EWMA Covariance Matrix
ewma_cov <- cov(ret_mat, use = "pairwise.complete.obs")
for (t in 2:n_days) {
  r_t <- ret_mat[t - 1, ]
  for (i in 1:n_assets) {
    for (j in i:n_assets) {
      if (!is.na(r_t[i]) && !is.na(r_t[j])) {
        val <- lambda * ewma_cov[i, j] + (1 - lambda) * (r_t[i] * r_t[j])
        ewma_cov[i, j] <- val
        ewma_cov[j, i] <- val
      }
    }
  }
}
ewma_cov <- as.matrix(nearPD(ewma_cov)$mat)

# B. 4-Tier Sample-Size Adaptive Volatility Engine
# ==============================================================================
# Tier 1 (< 60 obs)    : Peer + Index Prior with minimum volatility floor
# Tier 2 (60 - 249)    : Empirical Bayes Shrinkage: w*sigma_own + (1-w)*sigma_prior
# Tier 3 (250 - 500)   : GARCH(1,1) with alpha1 & beta1 shrunk via fixed.pars
# Tier 4 (> 500 obs)   : Full Unrestricted GARCH(1,1)
# ==============================================================================
garch_spec_full <- ugarchspec(
  variance.model     = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "std"
)

next_day_vols <- numeric(n_assets)
std_residuals <- matrix(NA, nrow = n_days, ncol = n_assets)
df_estimates  <- numeric()
garch_params  <- vector("list", n_assets)
regime_log    <- character(n_assets)

# First Pass: Fit Full GARCH on mature assets (> 500 obs) to pool peer alpha1 & beta1
mature_alphas <- numeric()
mature_betas  <- numeric()
mature_vols   <- numeric()
full_fits     <- vector("list", n_assets)

for (i in 1:n_assets) {
  r_clean <- ret_mat[!is.na(ret_mat[, i]), i]
  if (length(r_clean) > 500) {
    fit <- ugarchfit(spec = garch_spec_full, data = r_clean, solver = "hybrid")
    cf  <- coef(fit)
    full_fits[[i]] <- fit
    mature_alphas  <- c(mature_alphas, as.numeric(cf["alpha1"]))
    mature_betas   <- c(mature_betas,  as.numeric(cf["beta1"]))
    mature_vols    <- c(mature_vols,   as.numeric(sigma(ugarchforecast(fit, n.ahead = 1))))
  }
}

# Pooled Peer + NIFTY 50 Index Priors (with minimum volatility for daily floor of 1.25% ~ 20% annualized)
index_ewma_sd <- sd(tail(mkt_vec[!is.na(mkt_vec)], 60))
peer_prior_sd <- if (length(mature_vols) > 0) mean(mature_vols) else index_ewma_sd
prior_vol_sd  <- max(0.5 * peer_prior_sd + 0.5 * index_ewma_sd, 0.0125) # Floor = 1.25% daily

pooled_alpha  <- if (length(mature_alphas) > 0) mean(mature_alphas) else 0.08
pooled_beta   <- if (length(mature_betas)  > 0) mean(mature_betas)  else 0.88
k_shrink      <- 120 # Shrinkage prior strength (~6 months of trading days)

# Second Pass: Assign Volatility & Residuals by Observation Count (n)
for (i in 1:n_assets) {
  valid_idx <- which(!is.na(ret_mat[, i]))
  r_clean   <- ret_mat[valid_idx, i]
  n_obs     <- length(r_clean)
  sym_name  <- colnames(ret_mat)[i]
  
  if (n_obs > 500) {
    # --- TIER 4: Full Unrestricted GARCH(1,1) ---
    fit <- full_fits[[i]]
    cf  <- coef(fit)
    next_day_vols[i]            <- as.numeric(sigma(ugarchforecast(fit, n.ahead = 1)))
    std_residuals[valid_idx, i] <- as.numeric(residuals(fit, standardize = TRUE))
    df_estimates                <- c(df_estimates, cf["shape"])
    garch_params[[i]] <- list(is_garch = TRUE, omega = as.numeric(cf["omega"]),
                              alpha1 = as.numeric(cf["alpha1"]), beta1 = as.numeric(cf["beta1"]))
    regime_log[i] <- sprintf("%s (n=%d): Tier 4 Full GARCH(1,1)", sym_name, n_obs)
    
  } else if (n_obs >= 250) {
    # --- TIER 3: Shrunk-Parameter GARCH(1,1) via fixed.pars ---
    w_garch <- n_obs / (n_obs + k_shrink)
    # Estimate unconstrained first to blend alpha1 & beta1 toward peer pool
    fit_raw <- ugarchfit(spec = garch_spec_full, data = r_clean, solver = "hybrid")
    cf_raw  <- coef(fit_raw)
    
    shrunk_a <- w_garch * as.numeric(cf_raw["alpha1"]) + (1 - w_garch) * pooled_alpha
    shrunk_b <- w_garch * as.numeric(cf_raw["beta1"])  + (1 - w_garch) * pooled_beta
    if ((shrunk_a + shrunk_b) >= 0.995) {
      scale_ab <- 0.99 / (shrunk_a + shrunk_b)
      shrunk_a <- shrunk_a * scale_ab
      shrunk_b <- shrunk_b * scale_ab
    }
    
    garch_spec_shrunk <- ugarchspec(
      variance.model     = list(model = "sGARCH", garchOrder = c(1, 1)),
      mean.model         = list(armaOrder = c(0, 0), include.mean = FALSE),
      distribution.model = "std",
      fixed.pars         = list(alpha1 = shrunk_a, beta1 = shrunk_b)
    )
    fit_shrunk <- ugarchfit(spec = garch_spec_shrunk, data = r_clean, solver = "hybrid")
    cf_s       <- coef(fit_shrunk)
    
    next_day_vols[i]            <- as.numeric(sigma(ugarchforecast(fit_shrunk, n.ahead = 1)))
    std_residuals[valid_idx, i] <- as.numeric(residuals(fit_shrunk, standardize = TRUE))
    df_estimates                <- c(df_estimates, cf_s["shape"])
    garch_params[[i]] <- list(is_garch = TRUE, omega = as.numeric(cf_s["omega"]),
                              alpha1 = shrunk_a, beta1 = shrunk_b)
    regime_log[i] <- sprintf("%s (n=%d): Tier 3 Shrunk GARCH (w=%.2f)", sym_name, n_obs, w_garch)
    
  } else if (n_obs >= 60) {
    # --- TIER 2: Empirical Bayes Shrinkage Blend (Own EWMA + Peer/Index Prior) ---
    w_own <- n_obs / (n_obs + k_shrink)
    ewma_var <- var(r_clean[1:min(15, n_obs)])
    ewma_sd_series <- numeric(n_obs)
    for (k in seq_along(r_clean)) {
      ewma_sd_series[k] <- sqrt(ewma_var)
      ewma_var <- lambda * ewma_var + (1 - lambda) * (r_clean[k]^2)
    }
    sigma_own <- sqrt(ewma_var)
    
    next_day_vols[i]            <- w_own * sigma_own + (1 - w_own) * prior_vol_sd
    std_residuals[valid_idx, i] <- r_clean / pmax(ewma_sd_series, 1e-6)
    garch_params[[i]]           <- list(is_garch = FALSE)
    regime_log[i] <- sprintf("%s (n=%d): Tier 2 Shrinkage Blend (w=%.2f)", sym_name, n_obs, w_own)
    
  } else {
    # --- TIER 1 (< 60 obs): Peer + Index Prior with Floor ---
    next_day_vols[i]            <- prior_vol_sd
    std_residuals[valid_idx, i] <- r_clean / prior_vol_sd
    garch_params[[i]]           <- list(is_garch = FALSE)
    regime_log[i] <- sprintf("%s (n=%d): Tier 1 Peer+Index Prior (Floor Active)", sym_name, n_obs)
  }
}

R_ccc <- cor(std_residuals, use = "pairwise.complete.obs")
R_ccc[is.na(R_ccc)] <- 0
diag(R_ccc) <- 1
R_ccc <- as.matrix(nearPD(R_ccc, corr = TRUE)$mat)

D_next    <- diag(next_day_vols)
garch_cov <- D_next %*% R_ccc %*% D_next
avg_df    <- ifelse(length(df_estimates) > 0, max(round(mean(df_estimates)), 3), 5)


# C. Automatic Dispatcher: 1-Day Parametric vs. >1-Day Recursive Monte Carlo
if (horizon_days == 1) {
  engine_mode <- "Exact Closed-Form Parametric (Analytical)"
  message("\n[Engine Selected] 1-Day Horizon -> Running Exact Closed-Form Parametric Model...")
  
  sigma_p_ewma <- sqrt(as.numeric(t(weights) %*% ewma_cov %*% weights))
  z_99         <- qnorm(1 - alpha)
  var_99_ewma  <- V0 * sigma_p_ewma * z_99
  es_99_ewma   <- V0 * sigma_p_ewma * (dnorm(z_99) / alpha)
  
  sigma_p_garch <- sqrt(as.numeric(t(weights) %*% garch_cov %*% weights))
  scale_t       <- sqrt((avg_df - 2) / avg_df)
  t_99          <- qt(1 - alpha, df = avg_df)
  var_99_garch  <- V0 * sigma_p_garch * scale_t * t_99
  es_99_garch   <- V0 * sigma_p_garch * scale_t * (dt(t_99, df = avg_df) / alpha) * ((avg_df + t_99^2) / (avg_df - 1))
  
  x_min  <- -max(es_99_ewma, es_99_garch) * 1.50
  x_max  <-  max(es_99_ewma, es_99_garch) * 0.90
  x_grid <- seq(x_min * 1.2, x_max * 1.2, length.out = 2000)
  
  sd_inr_ewma  <- V0 * sigma_p_ewma
  sd_inr_garch <- V0 * sigma_p_garch * scale_t
  
  dens_df <- rbind(
    data.frame(Model = "EWMA (Normal)", PnL = x_grid, Dens = dnorm(x_grid, mean = 0, sd = sd_inr_ewma)),
    data.frame(Model = "GARCH(1,1) (Student-t)", PnL = x_grid, Dens = dt(x_grid / sd_inr_garch, df = avg_df) / sd_inr_garch)
  )
  dens_max <- max(dens_df$Dens)
  
} else {
  n_sims <- 50000
  engine_mode <- sprintf("Recursive Path-Dependent Monte Carlo (%d Days x %s Paths)", 
                         horizon_days, formatC(n_sims, format = "d", big.mark = ","))
  message(sprintf("\n[Engine Selected] %d-Day Horizon -> Triggering %s...", horizon_days, engine_mode))
  
  cum_ret_ewma <- matrix(0, nrow = n_sims, ncol = n_assets)
  L_ewma <- chol(ewma_cov)
  for (step in 1:horizon_days) {
    Z_step <- matrix(rnorm(n_sims * n_assets), nrow = n_sims, ncol = n_assets)
    cum_ret_ewma <- cum_ret_ewma + (Z_step %*% L_ewma)
  }
  pnl_ewma    <- V0 * as.vector((exp(cum_ret_ewma) - 1) %*% weights)
  var_99_ewma <- -quantile(pnl_ewma, probs = alpha)
  es_99_ewma  <- -mean(pnl_ewma[pnl_ewma <= -var_99_ewma])
  
  
  cum_ret_garch <- matrix(0, nrow = n_sims, ncol = n_assets)
  L_corr        <- chol(R_ccc)
  var_paths     <- matrix(rep(next_day_vols^2, each = n_sims), nrow = n_sims, ncol = n_assets)
  
  for (step in 1:horizon_days) {
    chi_sq       <- rchisq(n_sims, df = avg_df)
    scale_factor <- sqrt((avg_df - 2) / chi_sq)
    Z_corr       <- (matrix(rnorm(n_sims * n_assets), nrow = n_sims, ncol = n_assets) %*% L_corr) * scale_factor
    r_step        <- Z_corr * sqrt(var_paths)
    cum_ret_garch <- cum_ret_garch + r_step
    
    for (i in 1:n_assets) {
      gp <- garch_params[[i]]
      if (gp$is_garch) {
        var_paths[, i] <- gp$omega + gp$alpha1 * (r_step[, i]^2) + gp$beta1 * var_paths[, i]
      } else {
        var_paths[, i] <- lambda * var_paths[, i] + (1 - lambda) * (r_step[, i]^2)
      }
    }
  }
  pnl_garch    <- V0 * as.vector((exp(cum_ret_garch) - 1) %*% weights)
  var_99_garch <- -quantile(pnl_garch, probs = alpha)
  es_99_garch  <- -mean(pnl_garch[pnl_garch <= -var_99_garch])
  
  
  x_min <- -max(es_99_ewma, es_99_garch) * 1.50
  x_max <-  max(es_99_ewma, es_99_garch) * 0.90
  
  d_ewma  <- density(pnl_ewma)
  d_garch <- density(pnl_garch)
  dens_df <- rbind(
    data.frame(Model = "EWMA (Normal)", PnL = d_ewma$x, Dens = d_ewma$y),
    data.frame(Model = "GARCH(1,1) (Student-t)", PnL = d_garch$x, Dens = d_garch$y)
  )
  dens_max <- max(dens_df$Dens)
}

# ==============================================================================
# 4B. AUTOMATED COMMON-WINDOW PROXY VALIDATION CHECK
# ==============================================================================
proxy_map <- data_bundle$proxies

cat("\n\033[1;32m================ COMMON-WINDOW PROXY VALIDATION CHECK ================\033[0m\n")

if (length(proxy_map) == 0) {
  cat("STATUS: All stocks are accurately fetched and matched.\n")
  cat("========================================================================\n\n")
} else {
  approx_actuals <- names(proxy_map)
  approx_proxies <- unlist(proxy_map, use.names = FALSE)
  
  cat(sprintf("STATUS: Proxy approximation triggered for %d stock(s): %s\n", 
              length(approx_actuals), paste(approx_actuals, collapse = ", ")))
  
  standalone_results <- list()
  live_act_list      <- list()
  live_prx_list      <- list()
  
  for (k in seq_along(approx_actuals)) {
    act_sym <- approx_actuals[k]
    prx_tk  <- approx_proxies[k]
    act_px <- suppressWarnings(tryCatch({
      act_res <- resolve_nse_ticker(act_sym)
      Ad(getSymbols(act_res$ticker, src = "yahoo", from = Sys.Date() - 750, auto.assign = FALSE))
    }, error = function(e) NULL))
    
    prx_px <- Ad(getSymbols(prx_tk, src = "yahoo", from = Sys.Date() - 750, auto.assign = FALSE))
    
    if (is.null(act_px) || nrow(act_px) < 5) {
      cat(sprintf("  [Pre-IPO / Unlisted] %s has < 5 live trading days on exchange.\n", act_sym))
      cat(sprintf("  -> Risk metrics rely 100%% on proxy (%s); live common-window check will activate automatically post-listing.\n", prx_tk))
      next
    }
    
    
    r_act <- na.omit(Return.calculate(act_px, method = "log"))
    r_prx <- na.omit(Return.calculate(prx_px, method = "log"))
    
    common_xts <- na.omit(merge(r_act, r_prx, mkt_returns))
    colnames(common_xts) <- c("Actual", "Proxy", "Bench")
    
    live_act_list[[act_sym]] <- common_xts$Actual
    live_prx_list[[act_sym]] <- common_xts$Proxy
    
    b_act <- as.numeric(cov(common_xts$Actual, common_xts$Bench) / var(common_xts$Bench))
    b_prx <- as.numeric(cov(common_xts$Proxy,  common_xts$Bench) / var(common_xts$Bench))
    
    v_act <- as.numeric(quantile(common_xts$Actual, 0.01))
    v_prx <- as.numeric(quantile(common_xts$Proxy,  0.01))
    
    e_act <- mean(common_xts$Actual[common_xts$Actual <= v_act])
    e_prx <- mean(common_xts$Proxy[common_xts$Proxy   <= v_prx])
    
    standalone_results[[k]] <- data.frame(
      Stock_vs_Proxy = paste0(act_sym, " vs ", gsub("\\.(NS|BO)$", "", prx_tk)),
      Live_Days      = nrow(common_xts),
      Actual_Beta    = round(b_act, 3),
      Proxy_Beta     = round(b_prx, 3),
      Beta_Bias      = sprintf("%+.3f", b_prx - b_act),
      VaR99_Bias     = sprintf("%+.2f%%", (abs(v_prx) - abs(v_act)) * 100),
      ES99_Bias      = sprintf("%+.2f%%", (abs(e_prx) - abs(e_act)) * 100),
      Correlation    = round(as.numeric(cor(common_xts$Actual, common_xts$Proxy)), 3),
      stringsAsFactors = FALSE
    )
  }
  
  if (length(standalone_results) > 0) {
    standalone_df <- do.call(rbind, standalone_results)
    cat("\n--- 1. Standalone Distortion Over Overlapping Live Window ---\n")
    print(kable(standalone_df, format = "simple", align = "lrrrrrrr"))
    
    valid_syms   <- names(live_act_list)
    common_dates <- index(live_act_list[[1]])
    if (length(valid_syms) > 1) {
      for (s in valid_syms[-1]) {
        common_dates <- as.Date(intersect(common_dates, index(live_act_list[[s]])))
      }
    }
    
    ret_dates   <- as.Date(rownames(ret_mat))
    overlap_idx <- which(ret_dates %in% common_dates)
    
    if (length(overlap_idx) >= 5) {
      port_prx_mat <- ret_mat[overlap_idx, , drop = FALSE]
      port_act_mat <- port_prx_mat
      
      for (s in valid_syms) {
        if (s %in% colnames(port_act_mat)) {
          act_aligned <- as.numeric(live_act_list[[s]][ret_dates[overlap_idx]])
          if (length(act_aligned) == nrow(port_act_mat)) {
            port_act_mat[, s] <- act_aligned
          }
        }
      }
      
      port_act_mat[is.na(port_act_mat)] <- 0
      port_prx_mat[is.na(port_prx_mat)] <- 0
      
      p_act_ret <- as.numeric(port_act_mat %*% weights)
      p_prx_ret <- as.numeric(port_prx_mat %*% weights)
      b_win_ret <- mkt_vec[overlap_idx]
      
      pb_act <- cov(p_act_ret, b_win_ret) / var(b_win_ret)
      pb_prx <- cov(p_prx_ret, b_win_ret) / var(b_win_ret)
      
      pv_act <- abs(quantile(p_act_ret, 0.01))
      pv_prx <- abs(quantile(p_prx_ret, 0.01))
      
      pe_act <- abs(mean(p_act_ret[p_act_ret <= -pv_act]))
      pe_prx <- abs(mean(p_prx_ret[p_prx_ret <= -pv_prx]))
      
      port_comp_df <- data.frame(
        Portfolio_Metric = c("Portfolio Beta", "1-Day 99% VaR (%)", "1-Day 99% VaR (INR)", "1-Day 99% ES (%)", "1-Day 99% ES (INR)"),
        Actual_Live      = c(
          sprintf("%.3f", pb_act),
          sprintf("%.2f%%", pv_act * 100),
          paste0("₹", formatC(round(pv_act * V0), format = "d", big.mark = ",")),
          sprintf("%.2f%%", pe_act * 100),
          paste0("₹", formatC(round(pe_act * V0), format = "d", big.mark = ","))
        ),
        Proxy_Modeled    = c(
          sprintf("%.3f", pb_prx),
          sprintf("%.2f%%", pv_prx * 100),
          paste0("₹", formatC(round(pv_prx * V0), format = "d", big.mark = ",")),
          sprintf("%.2f%%", pe_prx * 100),
          paste0("₹", formatC(round(pe_prx * V0), format = "d", big.mark = ","))
        ),
        Proxy_Distortion = c(
          sprintf("%+.3f", pb_prx - pb_act),
          sprintf("%+.2f%%", (pv_prx - pv_act) * 100),
          sprintf("%+d INR", round((pv_prx - pv_act) * V0)),
          sprintf("%+.2f%%", (pe_prx - pe_act) * 100),
          sprintf("%+d INR", round((pe_prx - pe_act) * V0))
        ),
        stringsAsFactors = FALSE
      )
      
      cat(sprintf("\n--- 2. Portfolio-Level Distortion Over Common Window (%d Days) ---\n", length(overlap_idx)))
      print(kable(port_comp_df, format = "simple", align = "lrrr"))
    }
  }
  cat("========================================================================\n\n")
}


# ==============================================================================
# 5. EXECUTIVE SUMMARY TABLE & TAIL RISK PLOT
# ==============================================================================
garch_row_label <- if (any(!grepl("Tier 4", regime_log))) {
  "Adaptive 4-Tier GARCH / Shrinkage (Student-t)"
} else {
  "GARCH(1,1) (Student-t Fat Tails)"
}
exec_table <- data.frame(
  Risk_Engine    = c("EWMA (Lambda = 0.94, Normal)", garch_row_label),
  Portfolio_Beta = rep(sprintf("%.2f", port_beta), 2),
  VaR_99_INR     = formatC(round(c(var_99_ewma, var_99_garch), 0), format = "d", big.mark = ","),
  VaR_99_Pct     = paste0(round(c(var_99_ewma / V0, var_99_garch / V0) * 100, 2), "%"),
  ES_99_INR      = formatC(round(c(es_99_ewma, es_99_garch), 0), format = "d", big.mark = ","),
  ES_99_Pct      = paste0(round(c(es_99_ewma / V0, es_99_garch / V0) * 100, 2), "%"),
  ES_VaR_Ratio   = round(c(es_99_ewma / var_99_ewma, es_99_garch / var_99_garch), 2)
)
colnames(exec_table) <- c("Model Specification", "Portfolio Beta", "99% VaR (INR)", 
                          "99% VaR (%)", "99% ES (INR)", "99% ES (%)", "ES / VaR Ratio")

cat(sprintf("\n\033[1;32m================ PORTFOLIO RISK SUMMARY (%d-DAY HORIZON) ================\033[0m\n", horizon_days))
cat(sprintf("Method: %s\n", engine_mode))
cat(sprintf("Volatility Regimes: %s\n", paste(regime_log, collapse = " | ")))
print(kable(exec_table, format = "simple", align = "lrrrrrr"))
cat("=========================================================================\n\n")

metric_levels <- c("EWMA 99% VaR", "EWMA 99% ES", "GARCH 99% VaR", "GARCH 99% ES")
risk_lines <- data.frame(
  Metric = factor(metric_levels, levels = metric_levels),
  X_val  = c(-var_99_ewma, -es_99_ewma, -var_99_garch, -es_99_garch),
  Label  = c(
    paste0("-₹", formatC(round(var_99_ewma), format = "d", big.mark = ",")),
    paste0("-₹", formatC(round(es_99_ewma),  format = "d", big.mark = ",")),
    paste0("-₹", formatC(round(var_99_garch), format = "d", big.mark = ",")),
    paste0("-₹", formatC(round(es_99_garch),  format = "d", big.mark = ","))
  ),
  Y_pos  = dens_max * c(0.92, 0.72, 0.52, 0.32)
)

p_compare <- ggplot() +
  geom_area(data = dens_df, aes(x = PnL, y = Dens, fill = Model, color = Model),
            alpha = 0.25, linewidth = 0.7, position = "identity", show.legend = FALSE) +
  geom_vline(data = risk_lines, aes(xintercept = X_val, color = Metric, linetype = Metric), linewidth = 0.95) +
  geom_text(data = risk_lines, aes(x = X_val, y = Y_pos, label = Label, color = Metric),
            fontface = "bold", size = 2.8, hjust = 1.08, show.legend = FALSE) +
  scale_x_continuous(breaks = pretty_breaks(n = 12), labels = label_comma(prefix = "₹")) +
  coord_cartesian(xlim = c(x_min, x_max)) +
  scale_fill_manual(values = c("EWMA (Normal)" = "#3498db", "GARCH(1,1) (Student-t)" = "#e74c3c"), guide = "none") +
  scale_color_manual(name = NULL, values = c("EWMA (Normal)" = "#1f618d", "GARCH(1,1) (Student-t)" = "#b03a2e",
                                             "EWMA 99% VaR" = "#2980b9", "EWMA 99% ES" = "#154360",
                                             "GARCH 99% VaR" = "#e74c3c", "GARCH 99% ES" = "#922b21"), breaks = metric_levels) +
  scale_linetype_manual(name = NULL, values = c("EWMA 99% VaR" = "dashed", "EWMA 99% ES" = "solid",
                                                "GARCH 99% VaR" = "dashed", "GARCH 99% ES" = "solid"), breaks = metric_levels) +
  labs(
    title = sprintf("%d-Day Portfolio Tail Risk: EWMA vs. GARCH(1,1)", horizon_days),
    subtitle = sprintf("%s | V0: ₹%s | %s", engine_mode, formatC(V0, format = "d", big.mark = ","), weight_label),
    x = sprintf("Simulated %d-Day Profit / Loss (INR)", horizon_days),
    y = "Probability Density"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", legend.key.width = unit(1.2, "cm"),
        axis.text.x = element_text(angle = 35, hjust = 1, size = 9), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 12), plot.subtitle = element_text(size = 8.5, color = "gray30")) +
  guides(color = guide_legend(nrow = 2, byrow = TRUE))

print(p_compare)
# ==============================================================================
# 5B. COMPONENT VaR & COMPONENT EXPECTED SHORTFALL (EULER RISK ATTRIBUTION)
# ==============================================================================
cat(sprintf("\n\033[1;32m================ COMPONENT RISK ATTRIBUTION (%d-DAY HORIZON) ================\033[0m\n", horizon_days))

asset_syms    <- colnames(ret_mat)
position_vals <- V0 * weights

if (horizon_days == 1) {
  # --- 1. Exact Closed-Form Euler Decomposition (1-Day Analytical) ---
  # Marginal Contribution to Portfolio Volatility: (Sigma * w)_i / sigma_p
  mvol_ewma  <- as.numeric(ewma_cov %*% weights) / sigma_p_ewma
  mvol_garch <- as.numeric(garch_cov %*% weights) / sigma_p_garch
  
  # Component VaR & ES (Sum of components equals exact Portfolio VaR & ES)
  comp_var_ewma  <- position_vals * mvol_ewma  * z_99
  comp_es_ewma   <- position_vals * mvol_ewma  * (dnorm(z_99) / alpha)
  
  comp_var_garch <- position_vals * mvol_garch * scale_t * t_99
  comp_es_garch  <- position_vals * mvol_garch * scale_t * (dt(t_99, df = avg_df) / alpha) * ((avg_df + t_99^2) / (avg_df - 1))
  
} else {
  # --- 2. Monte Carlo Path-Dependent Euler Decomposition (>1-Day Horizon) ---
  # Individual Asset Simulated P&L paths across all 50,000 scenarios
  asset_pnl_ewma  <- sweep(exp(cum_ret_ewma) - 1,  2, position_vals, `*`)
  asset_pnl_garch <- sweep(exp(cum_ret_garch) - 1, 2, position_vals, `*`)
  
  # Component ES: Average asset loss during worst 1% portfolio tail scenarios
  tail_idx_ewma   <- which(pnl_ewma <= -var_99_ewma)
  tail_idx_garch  <- which(pnl_garch <= -var_99_garch)
  
  comp_es_ewma    <- -colMeans(asset_pnl_ewma[tail_idx_ewma, , drop = FALSE])
  comp_es_garch   <- -colMeans(asset_pnl_garch[tail_idx_garch, , drop = FALSE])
  
  # Component VaR: Conditional expectation of asset loss in narrow band around portfolio VaR
  band_ewma       <- which(abs(pnl_ewma + var_99_ewma)   <= quantile(abs(pnl_ewma + var_99_ewma), 0.02))
  band_garch      <- which(abs(pnl_garch + var_99_garch) <= quantile(abs(pnl_garch + var_99_garch), 0.02))
  
  raw_cvar_ewma   <- -colMeans(asset_pnl_ewma[band_ewma, , drop = FALSE])
  raw_cvar_garch  <- -colMeans(asset_pnl_garch[band_garch, , drop = FALSE])
  
  # Euler rescaling so Component VaRs sum cleanly to exact Portfolio VaR
  comp_var_ewma   <- raw_cvar_ewma  * (var_99_ewma  / sum(raw_cvar_ewma))
  comp_var_garch  <- raw_cvar_garch * (var_99_garch / sum(raw_cvar_garch))
}

# Standalone Undiversified VaR (to measure Diversification Benefit)
if (horizon_days == 1) {
  standalone_var_garch <- position_vals * next_day_vols * scale_t * t_99
} else {
  standalone_var_garch <- apply(asset_pnl_garch, 2, function(x) -quantile(x, probs = alpha))
}
div_benefit_inr <- sum(standalone_var_garch) - var_99_garch
div_benefit_pct <- (div_benefit_inr / sum(standalone_var_garch)) * 100

comp_table <- data.frame(
  Stock          = asset_syms,
  Weight_Pct     = sprintf("%.1f%%", weights * 100),
  EWMA_VaR_INR   = formatC(round(comp_var_ewma),  format = "d", big.mark = ","),
  EWMA_ES_INR    = formatC(round(comp_es_ewma),   format = "d", big.mark = ","),
  GARCH_VaR_INR  = formatC(round(comp_var_garch), format = "d", big.mark = ","),
  GARCH_VaR_Risk = sprintf("%.1f%%", (comp_var_garch / var_99_garch) * 100),
  GARCH_ES_INR   = formatC(round(comp_es_garch),  format = "d", big.mark = ","),
  GARCH_ES_Risk  = sprintf("%.1f%%", (comp_es_garch  / es_99_garch)  * 100),
  stringsAsFactors = FALSE
)

# Add Total Portfolio Row at the bottom to verify 100% Euler additivity
total_row <- data.frame(
  Stock          = "TOTAL PORTFOLIO",
  Weight_Pct     = "100.0%",
  EWMA_VaR_INR   = formatC(round(sum(comp_var_ewma)),  format = "d", big.mark = ","),
  EWMA_ES_INR    = formatC(round(sum(comp_es_ewma)),   format = "d", big.mark = ","),
  GARCH_VaR_INR  = formatC(round(sum(comp_var_garch)), format = "d", big.mark = ","),
  GARCH_VaR_Risk = "100.0%",
  GARCH_ES_INR   = formatC(round(sum(comp_es_garch)),  format = "d", big.mark = ","),
  GARCH_ES_Risk  = "100.0%",
  stringsAsFactors = FALSE
)

comp_table <- rbind(comp_table, total_row)
colnames(comp_table) <- c("NSE Stock", "Capital Wt", "EWMA VaR (₹)", "EWMA ES (₹)", 
                          "GARCH VaR (₹)", "VaR Risk %", "GARCH ES (₹)", "ES Risk %")

print(kable(comp_table, format = "simple", align = "lrrrrrrr"))
cat("------------------------------------------------------------------------------\n")
cat(sprintf("Undiversified GARCH VaR: ₹%s | Portfolio Diversification Benefit: ₹%s (%.1f%% risk reduction)\n",
            formatC(round(sum(standalone_var_garch)), format = "d", big.mark = ","),
            formatC(round(div_benefit_inr), format = "d", big.mark = ","),
            div_benefit_pct))
cat("==============================================================================\n\n")

# ==============================================================================
# 5C. FILTERED HISTORICAL SIMULATION (FHS): PORTFOLIO & COMPONENT VaR / ES
# ==============================================================================
cat(sprintf("\n\033[1;32m================ FILTERED HISTORICAL SIMULATION (FHS - %d-DAY) ================\033[0m\n", horizon_days))

# 1. Extract Complete Empirical Shock Rows (Standardized Residuals z_{t,i} = r_{t,i} / sigma_{t,i})
# Sampling full historical rows preserves true empirical cross-stock tail correlation & skewness
complete_shock_rows <- which(complete.cases(std_residuals))

if (length(complete_shock_rows) >= 30) {
  clean_shocks <- std_residuals[complete_shock_rows, , drop = FALSE]
  shock_source <- sprintf("Joint Multivariate Row-Bootstrap (%d complete shock days)", nrow(clean_shocks))
} else {
  # Fallback if an ultra-new IPO limits joint complete rows: column-wise empirical shock bootstrap
  clean_shocks <- apply(std_residuals, 2, function(col_z) {
    valid_z <- col_z[!is.na(col_z)]
    if (length(valid_z) > 0) sample(valid_z, size = max(250, n_days), replace = TRUE) else rnorm(max(250, n_days))
  })
  shock_source <- "Column-Wise Empirical Shock Bootstrap (short IPO overlap)"
}

n_fhs_sims <- 50000
n_pool     <- nrow(clean_shocks)

# 2. Simulate 50,000 Paths Combining Empirical Shocks with Current GARCH Forecast Volatility
if (horizon_days == 1) {
  boot_idx      <- sample.int(n_pool, size = n_fhs_sims, replace = TRUE)
  z_boot        <- clean_shocks[boot_idx, , drop = FALSE]
  # Multiply pure historical shocks by today's GARCH/Adaptive volatility forecast
  cum_ret_fhs   <- sweep(z_boot, 2, next_day_vols, `*`)
} else {
  cum_ret_fhs   <- matrix(0, nrow = n_fhs_sims, ncol = n_assets)
  fhs_var_paths <- matrix(rep(next_day_vols^2, each = n_fhs_sims), nrow = n_fhs_sims, ncol = n_assets)
  
  for (step in 1:horizon_days) {
    boot_idx    <- sample.int(n_pool, size = n_fhs_sims, replace = TRUE)
    z_step      <- clean_shocks[boot_idx, , drop = FALSE]
    r_step      <- z_step * sqrt(fhs_var_paths)
    cum_ret_fhs <- cum_ret_fhs + r_step
    
    # Evolve conditional variance recursively along each simulated path
    for (i in 1:n_assets) {
      gp <- garch_params[[i]]
      if (gp$is_garch) {
        fhs_var_paths[, i] <- gp$omega + gp$alpha1 * (r_step[, i]^2) + gp$beta1 * fhs_var_paths[, i]
      } else {
        fhs_var_paths[, i] <- lambda * fhs_var_paths[, i] + (1 - lambda) * (r_step[, i]^2)
      }
    }
  }
}

# 3. Portfolio-Level FHS VaR & ES (99% Confidence)
asset_pnl_fhs <- sweep(exp(cum_ret_fhs) - 1, 2, position_vals, `*`)
port_pnl_fhs  <- rowSums(asset_pnl_fhs)

var_99_fhs    <- -as.numeric(quantile(port_pnl_fhs, probs = alpha))
es_99_fhs     <- -mean(port_pnl_fhs[port_pnl_fhs <= -var_99_fhs])

# 4. Component-Wise FHS VaR & ES (Euler Tail Attribution)
tail_idx_fhs  <- which(port_pnl_fhs <= -var_99_fhs)
comp_es_fhs   <- -colMeans(asset_pnl_fhs[tail_idx_fhs, , drop = FALSE])

band_fhs      <- which(abs(port_pnl_fhs + var_99_fhs) <= quantile(abs(port_pnl_fhs + var_99_fhs), 0.02))
raw_cvar_fhs  <- -colMeans(asset_pnl_fhs[band_fhs, , drop = FALSE])
comp_var_fhs  <- raw_cvar_fhs * (var_99_fhs / sum(raw_cvar_fhs))

standalone_var_fhs <- apply(asset_pnl_fhs, 2, function(x) -as.numeric(quantile(x, probs = alpha)))
div_benefit_fhs    <- sum(standalone_var_fhs) - var_99_fhs
div_pct_fhs        <- (div_benefit_fhs / sum(standalone_var_fhs)) * 100

# 5. Display FHS Summary & Component Attribution Table
cat(sprintf("Method: Semi-Parametric Filtered Historical Simulation (50,000 Paths | %s)\n", shock_source))
cat(sprintf("Portfolio FHS 99%% VaR: ₹%s (%.2f%%) | Portfolio FHS 99%% ES: ₹%s (%.2f%%) | ES/VaR Ratio: %.2f\n\n",
            formatC(round(var_99_fhs), format = "d", big.mark = ","), (var_99_fhs / V0) * 100,
            formatC(round(es_99_fhs),  format = "d", big.mark = ","), (es_99_fhs  / V0) * 100,
            es_99_fhs / var_99_fhs))

fhs_table <- data.frame(
  Stock          = asset_syms,
  Weight_Pct     = sprintf("%.1f%%", weights * 100),
  Standalone_VaR = formatC(round(standalone_var_fhs), format = "d", big.mark = ","),
  FHS_Comp_VaR   = formatC(round(comp_var_fhs),       format = "d", big.mark = ","),
  VaR_Share_Pct  = sprintf("%.1f%%", (comp_var_fhs / var_99_fhs) * 100),
  FHS_Comp_ES    = formatC(round(comp_es_fhs),        format = "d", big.mark = ","),
  ES_Share_Pct   = sprintf("%.1f%%", (comp_es_fhs  / es_99_fhs)  * 100),
  stringsAsFactors = FALSE
)

fhs_total_row <- data.frame(
  Stock          = "TOTAL PORTFOLIO",
  Weight_Pct     = "100.0%",
  Standalone_VaR = formatC(round(sum(standalone_var_fhs)), format = "d", big.mark = ","),
  FHS_Comp_VaR   = formatC(round(sum(comp_var_fhs)),       format = "d", big.mark = ","),
  VaR_Share_Pct  = "100.0%",
  FHS_Comp_ES    = formatC(round(sum(comp_es_fhs)),        format = "d", big.mark = ","),
  ES_Share_Pct   = "100.0%",
  stringsAsFactors = FALSE
)

fhs_table <- rbind(fhs_table, fhs_total_row)
colnames(fhs_table) <- c("NSE Stock", "Capital Wt", "Standalone VaR (₹)", 
                         "FHS Comp VaR (₹)", "VaR Risk %", "FHS Comp ES (₹)", "ES Risk %")

print(kable(fhs_table, format = "simple", align = "lrrrrrr"))
cat("----------------------------------------------------------------------------------\n")
cat(sprintf("FHS Diversification Benefit: ₹%s (%.1f%% reduction vs. undiversified standalone VaR)\n",
            formatC(round(div_benefit_fhs), format = "d", big.mark = ","), div_pct_fhs))
cat("==================================================================================\n\n")

# ==============================================================================
# 5D. MONTE CARLO CONVERGENCE ERROR & PORTFOLIO RISK SENSITIVITY ANALYSIS
# ==============================================================================
cat(sprintf("\n\033[1;32m================ MONTE CARLO ERROR & SENSITIVITY ANALYSIS (%d-DAY) ================\033[0m\n", horizon_days))

# ------------------------------------------------------------------------------
# PART A: MONTE CARLO SIMULATION ERROR (STANDARD ERROR & 95% CONFIDENCE BOUNDS)
# ------------------------------------------------------------------------------
calc_mc_error <- function(pnl_vec, var_est, es_est, alpha_lvl = 0.01) {
  N <- length(pnl_vec)
  # 1. Asymptotic Quantile Standard Error: sqrt(alpha*(1-alpha)) / (f(VaR) * sqrt(N))
  kd <- density(pnl_vec, n = 2048)
  f_var <- approx(kd$x, kd$y, xout = -var_est, rule = 2)$y
  se_var <- sqrt(alpha_lvl * (1 - alpha_lvl)) / (max(f_var, 1e-12) * sqrt(N))
  
  # 2. Expected Shortfall Standard Error: sd(tail_losses) / sqrt(N_tail)
  tail_losses <- -pnl_vec[pnl_vec <= -var_est]
  se_es <- sd(tail_losses) / sqrt(length(tail_losses))
  
  return(list(
    se_var = se_var,
    ci_var_low = var_est - 1.96 * se_var,
    ci_var_high = var_est + 1.96 * se_var,
    rel_err_var = (se_var / var_est) * 100,
    se_es = se_es,
    ci_es_low = es_est - 1.96 * se_es,
    ci_es_high = es_est + 1.96 * se_es,
    rel_err_es = (se_es / es_est) * 100
  ))
}

# FHS always uses 50,000 Monte Carlo bootstrap paths; EWMA/GARCH use MC when horizon_days > 1
err_fhs <- calc_mc_error(port_pnl_fhs, var_99_fhs, es_99_fhs, alpha)

if (horizon_days > 1) {
  err_ewma  <- calc_mc_error(pnl_ewma,  var_99_ewma,  es_99_ewma,  alpha)
  err_garch <- calc_mc_error(pnl_garch, var_99_garch, es_99_garch, alpha)
  
  mc_err_df <- data.frame(
    Engine      = c("EWMA (MC 50k)", "GARCH / Adaptive (MC 50k)", "Filtered Hist. Sim (50k)"),
    VaR_Est     = paste0("₹", formatC(round(c(var_99_ewma, var_99_garch, var_99_fhs)), format = "d", big.mark = ",")),
    VaR_SE_Pct  = sprintf("±₹%s (%.2f%%)", formatC(round(c(err_ewma$se_var, err_garch$se_var, err_fhs$se_var)), format = "d", big.mark = ","),
                          c(err_ewma$rel_err_var, err_garch$rel_err_var, err_fhs$rel_err_var)),
    VaR_95_CI   = sprintf("[₹%s, ₹%s]",
                          formatC(round(c(err_ewma$ci_var_low, err_garch$ci_var_low, err_fhs$ci_var_low)), format = "d", big.mark = ","),
                          formatC(round(c(err_ewma$ci_var_high, err_garch$ci_var_high, err_fhs$ci_var_high)), format = "d", big.mark = ",")),
    ES_Est      = paste0("₹", formatC(round(c(es_99_ewma, es_99_garch, es_99_fhs)), format = "d", big.mark = ",")),
    ES_SE_Pct   = sprintf("±₹%s (%.2f%%)", formatC(round(c(err_ewma$se_es, err_garch$se_es, err_fhs$se_es)), format = "d", big.mark = ","),
                          c(err_ewma$rel_err_es, err_garch$rel_err_es, err_fhs$rel_err_es)),
    stringsAsFactors = FALSE
  )
} else {
  cat("Note: At 1-Day horizon, EWMA & GARCH are Exact Analytical (0 simulation error);\n")
  cat("Monte Carlo convergence diagnostics below apply to the 50,000-path FHS engine:\n\n")
  
  mc_err_df <- data.frame(
    Engine      = c("EWMA (1-Day Analytical)", "GARCH / Adaptive (1-Day Analytical)", "Filtered Hist. Sim (MC 50k)"),
    VaR_Est     = paste0("₹", formatC(round(c(var_99_ewma, var_99_garch, var_99_fhs)), format = "d", big.mark = ",")),
    VaR_SE_Pct  = c("₹0 (Exact)", "₹0 (Exact)",
                    sprintf("±₹%s (%.2f%%)", formatC(round(err_fhs$se_var), format = "d", big.mark = ","), err_fhs$rel_err_var)),
    VaR_95_CI   = c("Exact Closed-Form", "Exact Closed-Form",
                    sprintf("[₹%s, ₹%s]", formatC(round(err_fhs$ci_var_low), format = "d", big.mark = ","),
                            formatC(round(err_fhs$ci_var_high), format = "d", big.mark = ","))),
    ES_Est      = paste0("₹", formatC(round(c(es_99_ewma, es_99_garch, es_99_fhs)), format = "d", big.mark = ",")),
    ES_SE_Pct   = c("₹0 (Exact)", "₹0 (Exact)",
                    sprintf("±₹%s (%.2f%%)", formatC(round(err_fhs$se_es), format = "d", big.mark = ","), err_fhs$rel_err_es)),
    stringsAsFactors = FALSE
  )
}

colnames(mc_err_df) <- c("Risk Engine", "99% VaR", "VaR Std Error", "VaR 95% Conf. Interval", "99% ES", "ES Std Error")
print(kable(mc_err_df, format = "simple", align = "lrrrrr"))

# ------------------------------------------------------------------------------
# PART B: STRESS & PARAMETER SENSITIVITY MATRIX (BASE = GARCH / ADAPTIVE MODEL)
# ------------------------------------------------------------------------------
cat("\n--- Portfolio Risk Sensitivity & Stress Scenarios (vs. GARCH Base) ---\n")

# Helper to compute GARCH Student-t VaR & ES under perturbed covariance / df / weights
eval_stress_risk <- function(cov_mat, w_vec, df_val, hz_days) {
  sig_p   <- sqrt(as.numeric(t(w_vec) %*% cov_mat %*% w_vec))
  sc_t    <- sqrt((df_val - 2) / df_val)
  q_t     <- qt(1 - alpha, df = df_val)
  hz_mult <- sqrt(hz_days) # Analytical square-root-of-time scaling for instant stress comparison
  v_stress <- V0 * sig_p * sc_t * q_t * hz_mult
  e_stress <- V0 * sig_p * sc_t * (dt(q_t, df = df_val) / alpha) * ((df_val + q_t^2) / (df_val - 1)) * hz_mult
  return(c(var = v_stress, es = e_stress))
}

base_ref <- eval_stress_risk(garch_cov, weights, avg_df, horizon_days)

# Scenario 1: Volatility Spike +25% (e.g., India VIX surge)
s_vol25 <- eval_stress_risk(garch_cov * (1.25^2), weights, avg_df, horizon_days)

# Scenario 2: Severe Volatility Shock +50% (Market crash regime)
s_vol50 <- eval_stress_risk(garch_cov * (1.50^2), weights, avg_df, horizon_days)

# Scenario 3: Correlation Breakdown (All pairwise correlations jump to 0.90)
R_crisis <- matrix(0.90, nrow = n_assets, ncol = n_assets)
diag(R_crisis) <- 1
cov_crisis <- D_next %*% R_crisis %*% D_next
s_corr90 <- eval_stress_risk(cov_crisis, weights, avg_df, horizon_days)

# Scenario 4: Extreme Fat Tails (Student-t df drops to 3.0)
s_df3 <- eval_stress_risk(garch_cov, weights, 3.0, horizon_days)

# Scenario 5: Concentration Shift (+10% weight reallocated to highest-Beta stock)
hi_beta_idx <- which.max(stock_betas)
lo_beta_idx <- which.min(stock_betas)
w_conc <- weights
shift_amt <- min(0.10, w_conc[lo_beta_idx])
w_conc[hi_beta_idx] <- w_conc[hi_beta_idx] + shift_amt
w_conc[lo_beta_idx] <- w_conc[lo_beta_idx] - shift_amt
s_conc <- eval_stress_risk(garch_cov, w_conc, avg_df, horizon_days)

stress_list <- list(
  "Base Case (Current GARCH)" = base_ref,
  "Volatility Shock (+25% VIX)" = s_vol25,
  "Severe Vol Shock (+50% VIX)" = s_vol50,
  "Crisis Correlation (rho = 0.90)" = s_corr90,
  "Extreme Fat Tails (df = 3.0)" = s_df3
)
stress_list[[sprintf("Concentration (+%.0f%% in %s)", shift_amt * 100, asset_syms[hi_beta_idx])]] <- s_conc

sens_df <- data.frame(
  Scenario     = names(stress_list),
  Stressed_VaR = paste0("₹", formatC(round(sapply(stress_list, `[`, "var")), format = "d", big.mark = ",")),
  VaR_Delta    = sprintf("%+.1f%%", ((sapply(stress_list, `[`, "var") / base_ref["var"]) - 1) * 100),
  Stressed_ES  = paste0("₹", formatC(round(sapply(stress_list, `[`, "es")),  format = "d", big.mark = ",")),
  ES_Delta     = sprintf("%+.1f%%", ((sapply(stress_list, `[`, "es")  / base_ref["es"])  - 1) * 100),
  stringsAsFactors = FALSE
)
sens_df$VaR_Delta[1] <- "Baseline"
sens_df$ES_Delta[1]  <- "Baseline"

colnames(sens_df) <- c("Stress / Sensitivity Scenario", "99% VaR (INR)", "VaR Impact", "99% ES (INR)", "ES Impact")
print(kable(sens_df, format = "simple", align = "lrrrr"))
cat("==================================================================================\n\n")

# ==============================================================================
# 6. STRICTLY CAUSAL MULTIVARIATE BACKTESTING (VaR & EXPECTED SHORTFALL)
# ==============================================================================
cat("\n\033[1;32m================ TRUE MULTIVARIATE VaR & ES BACKTESTING ================\033[0m\n")
cat("Architecture: Strictly Causal Bottom-Up Asset Recursion + Expanding Student-t df_t\n\n")

# 1. Align Active Portfolio Window (Start only once all portfolio assets have active returns)
active_rows    <- which(complete.cases(ret_mat))
first_active   <- if (length(active_rows) >= 120) min(active_rows) else 1
active_ret_mat <- ret_mat[first_active:n_days, , drop = FALSE]
active_ret_mat[is.na(active_ret_mat)] <- 0

hist_port_pnl <- V0 * as.numeric((exp(active_ret_mat) - 1) %*% weights)
active_dates  <- as.Date(rownames(active_ret_mat))
n_active      <- nrow(active_ret_mat)

burn_in <- min(60, floor(n_active * 0.25))
oos_idx <- (burn_in + 1):n_active
n_oos   <- length(oos_idx)

# OOS Forecast Storage: VaR, ES & Portfolio Volatility
oos_var_ewma  <- numeric(n_oos)
oos_var_garch <- numeric(n_oos)
oos_var_fhs   <- numeric(n_oos)

oos_es_ewma   <- numeric(n_oos)
oos_es_garch  <- numeric(n_oos)
oos_es_fhs    <- numeric(n_oos)

oos_sig_ewma  <- numeric(n_oos)
oos_sig_garch <- numeric(n_oos)
oos_sig_fhs   <- numeric(n_oos)

# 2. Initialize Strictly Causal Asset Variance States at End of Burn-In
Sigma_ewma_t <- cov(active_ret_mat[1:burn_in, , drop = FALSE])
Sigma_ewma_t <- as.matrix(nearPD(Sigma_ewma_t)$mat)

sigma2_asset_t <- apply(active_ret_mat[1:burn_in, , drop = FALSE], 2, var)
for (i in 1:n_assets) {
  if (sum(!is.na(ret_mat[, i])) < 60) {
    sigma2_asset_t[i] <- prior_vol_sd^2
  }
}

causal_z_mat <- matrix(0, nrow = n_active, ncol = n_assets)
for (t_init in 1:burn_in) {
  causal_z_mat[t_init, ] <- active_ret_mat[t_init, ] / pmax(sqrt(sigma2_asset_t), 1e-6)
}

z_99_bt    <- qnorm(1 - alpha)
es_mult_n  <- dnorm(z_99_bt) / alpha
n_bt_sims  <- 5000
df_causal  <- 5.0

# 3. Step Day-by-Day Through Every Out-of-Sample Trading Day (Zero Look-Ahead)
for (step_k in seq_along(oos_idx)) {
  t_curr <- oos_idx[step_k]
  
  # Periodically update Student-t df using ONLY past causal residuals [1 : t_curr - 1]
  if (step_k == 1 || (step_k %% 25 == 0)) {
    past_z_vec <- as.numeric(causal_z_mat[1:(t_curr - 1), ])
    past_z_vec <- past_z_vec[is.finite(past_z_vec) & abs(past_z_vec) < 15]
    if (length(past_z_vec) >= 100) {
      t_fit <- suppressWarnings(tryCatch(
        MASS::fitdistr(past_z_vec, densfun = "t", start = list(m = 0, s = 1, df = 5), lower = c(-1, 1e-4, 2.5)),
        error = function(e) NULL
      ))
      if (!is.null(t_fit)) {
        df_causal <- min(max(as.numeric(t_fit$estimate["df"]), 2.5), 30.0)
      }
    }
  }
  
  scale_t_curr <- sqrt((df_causal - 2) / df_causal)
  t_99_curr    <- qt(1 - alpha, df = df_causal)
  es_mult_t    <- scale_t_curr * (dt(t_99_curr, df = df_causal) / alpha) * ((df_causal + t_99_curr^2) / (df_causal - 1))
  
  # Strictly causal correlation matrix estimated from past residuals [1 : t_curr - 1]
  R_causal_t <- cor(causal_z_mat[1:(t_curr - 1), , drop = FALSE])
  R_causal_t[is.na(R_causal_t)] <- 0
  diag(R_causal_t) <- 1
  R_causal_t <- as.matrix(nearPD(R_causal_t, corr = TRUE)$mat)
  
  # --- ENGINE 1: Multivariate EWMA VaR & ES Forecast ---
  sig_p_ewma_t          <- sqrt(as.numeric(t(weights) %*% Sigma_ewma_t %*% weights))
  oos_sig_ewma[step_k]  <- V0 * sig_p_ewma_t
  oos_var_ewma[step_k]  <- oos_sig_ewma[step_k] * z_99_bt
  oos_es_ewma[step_k]   <- oos_sig_ewma[step_k] * es_mult_n
  
  # --- ENGINE 2: Multivariate 4-Tier GARCH / Shrinkage VaR & ES Forecast ---
  sd_vec_t              <- sqrt(sigma2_asset_t)
  Sigma_garch_t         <- diag(sd_vec_t) %*% R_causal_t %*% diag(sd_vec_t)
  sig_p_garch_t         <- sqrt(as.numeric(t(weights) %*% Sigma_garch_t %*% weights))
  oos_sig_garch[step_k] <- V0 * sig_p_garch_t
  oos_var_garch[step_k] <- oos_sig_garch[step_k] * scale_t_curr * t_99_curr
  oos_es_garch[step_k]  <- oos_sig_garch[step_k] * es_mult_t
  
  # --- ENGINE 3: Multivariate Filtered Historical Simulation (FHS) VaR & ES ---
  boot_rows             <- sample.int(t_curr - 1, size = n_bt_sims, replace = TRUE)
  z_boot_t              <- causal_z_mat[boot_rows, , drop = FALSE]
  sim_ret_t             <- sweep(z_boot_t, 2, sd_vec_t, `*`)
  sim_pnl_t             <- V0 * as.numeric((exp(sim_ret_t) - 1) %*% weights)
  
  var_fhs_t             <- -as.numeric(quantile(sim_pnl_t, probs = alpha))
  oos_var_fhs[step_k]   <- var_fhs_t
  oos_es_fhs[step_k]    <- -mean(sim_pnl_t[sim_pnl_t <= -var_fhs_t])
  oos_sig_fhs[step_k]   <- sd(sim_pnl_t)
  
  # --- RECURSIVE STATE UPDATE USING REALIZED DAY t_curr RETURNS ---
  r_obs <- active_ret_mat[t_curr, ]
  causal_z_mat[t_curr, ] <- r_obs / pmax(sd_vec_t, 1e-6)
  Sigma_ewma_t <- lambda * Sigma_ewma_t + (1 - lambda) * (r_obs %o% r_obs)
  
  for (i in 1:n_assets) {
    n_obs_i <- sum(!is.na(ret_mat[, i]))
    gp      <- garch_params[[i]]
    if (n_obs_i < 60) {
      sigma2_asset_t[i] <- prior_vol_sd^2
    } else if (gp$is_garch) {
      sigma2_asset_t[i] <- gp$omega + gp$alpha1 * (r_obs[i]^2) + gp$beta1 * sigma2_asset_t[i]
    } else {
      ewma_i_next       <- lambda * sigma2_asset_t[i] + (1 - lambda) * (r_obs[i]^2)
      w_own_i           <- n_obs_i / (n_obs_i + k_shrink)
      sigma2_asset_t[i] <- (w_own_i * sqrt(ewma_i_next) + (1 - w_own_i) * prior_vol_sd)^2
    }
  }
}

oos_realized <- hist_port_pnl[oos_idx]
oos_dates    <- active_dates[oos_idx]

# ==============================================================================
# 6A. VaR STATISTICAL BACKTEST ENGINE (KUPIEC, CHRISTOFFERSEN CC & BASEL)
# ==============================================================================
evaluate_var_backtest <- function(realized_pnl, var_forecast, alpha_lvl = 0.01) {
  T_obs  <- length(realized_pnl)
  hits   <- as.integer(realized_pnl < -var_forecast)
  N      <- sum(hits)
  pi_hat <- N / T_obs
  exp_n  <- T_obs * alpha_lvl
  
  if (N == 0) {
    lr_pof <- -2 * (T_obs * log(1 - alpha_lvl))
  } else if (N == T_obs) {
    lr_pof <- -2 * (T_obs * log(alpha_lvl))
  } else {
    log_L0 <- (T_obs - N) * log(1 - alpha_lvl) + N * log(alpha_lvl)
    log_L1 <- (T_obs - N) * log(1 - pi_hat)    + N * log(pi_hat)
    lr_pof <- max(0, -2 * (log_L0 - log_L1))
  }
  p_pof <- 1 - pchisq(lr_pof, df = 1)
  
  h_prev <- hits[-T_obs]
  h_curr <- hits[-1]
  n00 <- sum(h_prev == 0 & h_curr == 0)
  n01 <- sum(h_prev == 0 & h_curr == 1)
  n10 <- sum(h_prev == 1 & h_curr == 0)
  n11 <- sum(h_prev == 1 & h_curr == 1)
  
  if (N < 2 || (n00 + n01) == 0 || (n10 + n11) == 0 || (n01 + n11) == 0 || (n00 + n10) == 0) {
    lr_ind <- NA_real_; p_ind <- NA_real_; lr_cc <- NA_real_; p_cc <- NA_real_
  } else {
    pi01   <- n01 / (n00 + n01)
    pi11   <- n11 / (n10 + n11)
    pi_all <- (n01 + n11) / (n00 + n01 + n10 + n11)
    
    ll_ind0 <- (n00 + n10) * log(1 - pi_all) + (n01 + n11) * log(pi_all)
    ll_ind1 <- (if (n00 > 0) n00 * log(1 - pi01) else 0) +
      (if (n01 > 0) n01 * log(pi01)     else 0) +
      (if (n10 > 0) n10 * log(1 - pi11) else 0) +
      (if (n11 > 0) n11 * log(pi11)     else 0)
    
    lr_ind <- max(0, -2 * (ll_ind0 - ll_ind1))
    p_ind  <- 1 - pchisq(lr_ind, df = 1)
    lr_cc  <- lr_pof + lr_ind
    p_cc   <- 1 - pchisq(lr_cc, df = 2)
  }
  
  scaled_250 <- (N / T_obs) * 250
  basel_zone <- if (scaled_250 <= 4.99) "GREEN (Pass)" else if (scaled_250 <= 9.99) "YELLOW (Caution)" else "RED (Fail)"
  
  verdict <- if (is.na(p_cc)) {
    if (p_pof >= 0.05) "PASS (POF Only; Indep N/A)" else "REJECT (Mis-calibrated)"
  } else if (p_cc >= 0.05 && p_pof >= 0.05 && p_ind >= 0.05) {
    "PASS (Joint CC Valid)"
  } else if (p_pof >= 0.05 && p_ind < 0.05) {
    "WARN (Breach Clustering)"
  } else {
    "REJECT (Joint CC Fail)"
  }
  
  return(list(days = T_obs, exp_n = exp_n, actual = N, rate = pi_hat * 100,
              p_pof = p_pof, p_ind = p_ind, p_cc = p_cc, zone = basel_zone, verdict = verdict))
}

bt_ewma  <- evaluate_var_backtest(oos_realized, oos_var_ewma,  alpha)
bt_garch <- evaluate_var_backtest(oos_realized, oos_var_garch, alpha)
bt_fhs   <- evaluate_var_backtest(oos_realized, oos_var_fhs,   alpha)

fmt_pval <- function(p) ifelse(is.na(p), "NA", sprintf("%.3f", p))

cat("--- TABLE 1: 99% VALUE-AT-RISK (VaR) BACKTEST ---\n")
bt_table <- data.frame(
  Model         = c("Multivariate EWMA (Normal)", paste0("Multivariate ", garch_row_label), "Multivariate Filtered Hist. Sim (FHS)"),
  OOS_Days      = c(bt_ewma$days, bt_garch$days, bt_fhs$days),
  Exp_Breaches  = round(c(bt_ewma$exp_n, bt_garch$exp_n, bt_fhs$exp_n), 1),
  Actual_Hits   = c(bt_ewma$actual, bt_garch$actual, bt_fhs$actual),
  Hit_Rate      = sprintf("%.2f%%", c(bt_ewma$rate, bt_garch$rate, bt_fhs$rate)),
  Kupiec_pVal   = fmt_pval(c(bt_ewma$p_pof, bt_garch$p_pof, bt_fhs$p_pof)),
  Indep_pVal    = fmt_pval(c(bt_ewma$p_ind, bt_garch$p_ind, bt_fhs$p_ind)),
  Joint_CC_pVal = fmt_pval(c(bt_ewma$p_cc,  bt_garch$p_cc,  bt_fhs$p_cc)),
  Basel_Zone    = c(bt_ewma$zone, bt_garch$zone, bt_fhs$zone),
  Final_Verdict = c(bt_ewma$verdict, bt_garch$verdict, bt_fhs$verdict),
  stringsAsFactors = FALSE
)
colnames(bt_table) <- c("Bottom-Up Portfolio Engine", "OOS Days", "Exp (1%)", "Actual", 
                        "Breach %", "Kupiec p", "Indep p", "Joint CC p", "Basel Zone", "Backtest Verdict")
print(kable(bt_table, format = "simple", align = "lrrrrrrrll"))

# ==============================================================================
# 6B. EXPECTED SHORTFALL (ES) BACKTEST ENGINE (ACERBI-SZEKELY Z2 & MCNEIL-FREY)
# ==============================================================================
evaluate_es_backtest <- function(realized_pnl, var_forecast, es_forecast, sig_forecast, alpha_lvl = 0.01, n_boot = 2000) {
  T_obs      <- length(realized_pnl)
  loss_vec   <- -realized_pnl
  breach_idx <- which(loss_vec > var_forecast)
  N_breach   <- length(breach_idx)
  
 # 1. Acerbi & Szekely (2014) Z2 Statistic: E[Z2] = 0 under accurate ES; Z2 < 0 flags underestimation
  
  z2_stat <- 1 - (1 / (T_obs * alpha_lvl)) * sum(loss_vec[breach_idx] / pmax(es_forecast[breach_idx], 1e-6))
  if (N_breach == 0) {
    return(list(
      breaches     = 0,
      avg_fcst_es  = NA_real_,
      avg_real_es  = NA_real_,
      severity_rat = NA_real_,
      z2_stat      = z2_stat,
      mf_pval      = NA_real_,
      es_verdict   = "PASS (0 Tail Breaches)"
    ))
  }
  avg_fcst_es  <- mean(es_forecast[breach_idx])
  avg_real_es  <- mean(loss_vec[breach_idx])
  severity_rat <- avg_real_es / avg_fcst_es
  
 # 2. McNeil & Frey (2000) Standardized Exceedance Residual Test
  
  exc_resid <- (loss_vec[breach_idx] - es_forecast[breach_idx]) / pmax(sig_forecast[breach_idx], 1e-6)
  if (N_breach == 1) {
    mf_pval <- ifelse(exc_resid[1] <= 0, 1.0, 0.0)
  } else {
    obs_t   <- mean(exc_resid) / (sd(exc_resid) / sqrt(N_breach))
    shifted <- exc_resid - mean(exc_resid)
    boot_t  <- replicate(n_boot, {
      b_samp <- sample(shifted, size = N_breach, replace = TRUE)
      s_sd   <- sd(b_samp)
      if (is.na(s_sd) || s_sd < 1e-12) 0 else mean(b_samp) / (s_sd / sqrt(N_breach))
    })
    mf_pval <- mean(boot_t >= obs_t)
  }
  es_verdict <- if (mf_pval >= 0.05 && z2_stat >= -0.50) {
    "PASS (ES Well-Calibrated)"
  } else if (mf_pval >= 0.05 && z2_stat < -0.50) {
    "WARN (High Breach Frequency)"
  } else {
    "REJECT (ES Underestimates Tail)"
  }
  return(list(
    breaches     = N_breach,
    avg_fcst_es  = avg_fcst_es,
    avg_real_es  = avg_real_es,
    severity_rat = severity_rat,
    z2_stat      = z2_stat,
    mf_pval      = mf_pval,
    es_verdict   = es_verdict
  ))
}
es_bt_ewma  <- evaluate_es_backtest(oos_realized, oos_var_ewma,  oos_es_ewma,  oos_sig_ewma,  alpha)
es_bt_garch <- evaluate_es_backtest(oos_realized, oos_var_garch, oos_es_garch, oos_sig_garch, alpha)
es_bt_fhs   <- evaluate_es_backtest(oos_realized, oos_var_fhs,   oos_es_fhs,   oos_sig_fhs,   alpha)
fmt_inr_na <- function(x) ifelse(is.na(x), "N/A", paste0("₹", formatC(round(x), format = "d", big.mark = ",")))
fmt_rat_na <- function(x) ifelse(is.na(x), "N/A", sprintf("%.2fx", x))
cat("\n--- TABLE 2: 99% EXPECTED SHORTFALL (ES) BACKTEST ---\n")
es_bt_table <- data.frame(
  Model          = c("Multivariate EWMA (Normal)", paste0("Multivariate ", garch_row_label), "Multivariate Filtered Hist. Sim (FHS)"),
  Tail_Breaches  = c(es_bt_ewma$breaches, es_bt_garch$breaches, es_bt_fhs$breaches),
  Avg_Fcst_ES    = fmt_inr_na(c(es_bt_ewma$avg_fcst_es, es_bt_garch$avg_fcst_es, es_bt_fhs$avg_fcst_es)),
  Avg_Real_Loss  = fmt_inr_na(c(es_bt_ewma$avg_real_es, es_bt_garch$avg_real_es, es_bt_fhs$avg_real_es)),
  Severity_Ratio = fmt_rat_na(c(es_bt_ewma$severity_rat, es_bt_garch$severity_rat, es_bt_fhs$severity_rat)),
  Acerbi_Z2      = sprintf("%+.3f", c(es_bt_ewma$z2_stat, es_bt_garch$z2_stat, es_bt_fhs$z2_stat)),
  McNeil_Frey_p  = fmt_pval(c(es_bt_ewma$mf_pval, es_bt_garch$mf_pval, es_bt_fhs$mf_pval)),
  ES_Verdict     = c(es_bt_ewma$es_verdict, es_bt_garch$es_verdict, es_bt_fhs$es_verdict),
  stringsAsFactors = FALSE
)
colnames(es_bt_table) <- c("Bottom-Up Portfolio Engine", "Breaches", "Avg Fcst ES", "Avg Real Loss",
                           "Real/Fcst Ratio", "Acerbi Z2", "McNeil-Frey p", "ES Backtest Verdict")
print(kable(es_bt_table, format = "simple", align = "lrrrrrrl"))
cat("--------------------------------------------------------------------------------------------------\n")
if (length(proxy_map) > 0) {
  cat(sprintf("Proxy Note: Backtest reflects proxy-stitched history for [%s].\n",
              paste(names(proxy_map), collapse = ", ")))
}
cat("Validation Note: Strictly causal df_t & R_t estimated up to t-1. Severity Ratio <= 1.00x indicates\n")
cat("conservative tail coverage. Acerbi Z2 near 0 confirms joint VaR+ES calibration; McNeil-Frey p >= 0.05 passes.\n")
cat("==================================================================================================\n\n")

# 5. Out-of-Sample Multivariate VaR Exceedance Chart

bt_plot_df <- data.frame(
  Date      = oos_dates,
  PnL       = oos_realized,
  EWMA_VaR  = -oos_var_ewma,
  GARCH_VaR = -oos_var_garch,
  FHS_VaR   = -oos_var_fhs,
  Breach    = oos_realized < -oos_var_fhs
)
p_backtest <- ggplot(bt_plot_df, aes(x = Date)) +
  geom_col(aes(y = PnL), fill = "gray72", alpha = 0.65, width = 1) +
  geom_line(aes(y = EWMA_VaR,  color = "Multivariate EWMA VaR"),  linewidth = 0.60, linetype = "dotted") +
  geom_line(aes(y = GARCH_VaR, color = "Multivariate GARCH VaR"), linewidth = 0.75, linetype = "dashed") +
  geom_line(aes(y = FHS_VaR,   color = "Multivariate FHS VaR"),   linewidth = 0.85) +
  geom_point(data = subset(bt_plot_df, Breach), aes(y = PnL, color = "FHS VaR Breach"), size = 2.2) +
  scale_y_continuous(labels = label_comma(prefix = "₹")) +
  scale_color_manual(
    name = NULL,
    values = c(
      "Multivariate FHS VaR"   = "#1e8449",
      "Multivariate GARCH VaR" = "#c0392b",
      "Multivariate EWMA VaR"  = "#2980b9",
      "FHS VaR Breach"         = "#e74c3c"
    )
  ) +
  labs(
    title    = sprintf("True Bottom-Up Multivariate 99%% VaR Backtest (%d OOS Days)", n_oos),
    subtitle = sprintf("FHS Hits: %d / %.1f Exp (%.2f%%, %s) | GARCH Hits: %d (%.2f%%, %s)",
                       bt_fhs$actual, bt_fhs$exp_n, bt_fhs$rate, bt_fhs$zone,
                       bt_garch$actual, bt_garch$rate, bt_garch$zone),
    x        = NULL,
    y        = "Daily Realized P&L vs. Multivariate VaR (INR)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position  = "top",
    panel.grid.minor = element_blank(),
    plot.title       = element_text(face = "bold", size = 12),
    plot.subtitle    = element_text(size = 8.8, color = "gray30")
  )
print(p_backtest)


  
  