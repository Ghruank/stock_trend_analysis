options(warn = -1)
set.seed(42)

suppressPackageStartupMessages({
  library(quantmod)
  library(ggplot2)
  library(TTR)
  library(tseries)
  library(forecast)
  library(e1071)
  library(PerformanceAnalytics)
  library(dplyr)
  library(lubridate)
  library(xts)
  library(zoo)
})

dir.create("plots", showWarnings = FALSE)

# ============================================================
# PART A: DATA COLLECTION AND PREPARATION
# ============================================================

cat("=== PART A: DATA COLLECTION AND PREPARATION ===\n\n")

# A1: Data Acquisition
getSymbols("SOLARINDS.NS", from = "2023-04-01", to = "2026-03-31",
           src = "yahoo", auto.assign = TRUE)

solar_xts <- SOLARINDS.NS

solar_df <- data.frame(
  Date     = index(solar_xts),
  Open     = as.numeric(solar_xts[, 1]),
  High     = as.numeric(solar_xts[, 2]),
  Low      = as.numeric(solar_xts[, 3]),
  Close    = as.numeric(solar_xts[, 4]),
  Volume   = as.numeric(solar_xts[, 5]),
  Adjusted = as.numeric(solar_xts[, 6])
)

na_before <- sum(is.na(solar_df[, -1]))
solar_df  <- solar_df %>% mutate(across(-Date, ~na.locf(., na.rm = FALSE)))
na_after  <- sum(is.na(solar_df[, -1]))

cat(sprintf("Rows affected by na.locf: %d\n", na_before - na_after))
cat(sprintf("Total trading days: %d\n\n", nrow(solar_df)))
cat("--- First 10 rows ---\n"); print(head(solar_df, 10))
cat("\n--- Last 10 rows ---\n");  print(tail(solar_df, 10))

# A2: Summary Statistics
adj <- solar_df$Adjusted

price_summary <- c(
  Mean     = mean(adj,    na.rm = TRUE),
  Median   = median(adj,  na.rm = TRUE),
  SD       = sd(adj,      na.rm = TRUE),
  Min      = min(adj,     na.rm = TRUE),
  Max      = max(adj,     na.rm = TRUE),
  Q1       = as.numeric(quantile(adj, 0.25, na.rm = TRUE)),
  Q3       = as.numeric(quantile(adj, 0.75, na.rm = TRUE)),
  IQR      = IQR(adj,     na.rm = TRUE),
  Skewness = e1071::skewness(adj, na.rm = TRUE),
  Kurtosis = e1071::kurtosis(adj, na.rm = TRUE)
)

cat("\n--- Adjusted Price Summary Statistics ---\n")
print(round(price_summary, 4))

# ============================================================
# PART B: VISUALISATION OF PRICE TRENDS
# ============================================================

cat("\n=== PART B: VISUALISATION ===\n\n")

# B1: Adjusted Close Line Chart
ref_date <- as.Date("2026-02-28")
y_max    <- max(solar_df$Adjusted, na.rm = TRUE)

p_b1 <- ggplot(solar_df, aes(x = Date, y = Adjusted)) +
  geom_line(color = "#1f77b4", linewidth = 0.7) +
  geom_vline(xintercept = as.numeric(ref_date),
             color = "red", linetype = "dashed", linewidth = 0.85) +
  annotate("text", x = ref_date, y = y_max * 0.95,
           label = "West Asian War\nEscalation", color = "red",
           hjust = 1.08, size = 3.2, fontface = "italic") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  labs(title    = "Solar Industries India Ltd \u2014 Adjusted Closing Price (Apr 2023 \u2013 Mar 2026)",
       subtitle = "NSE: SOLARINDS | Explosives & Defence Sector",
       x = "Date", y = "Adjusted Close Price (\u20b9)") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x      = element_text(angle = 45, hjust = 1),
        panel.grid.major = element_line(color = "grey88"),
        panel.grid.minor = element_line(color = "grey94"))

ggsave("plots/B1_adjusted_close.png", p_b1, dpi = 150, width = 10, height = 6)
cat("Saved: plots/B1_adjusted_close.png\n")

# B2: Monthly Returns Distribution
solar_df <- solar_df %>% mutate(Month = floor_date(Date, "month"))

monthly_close <- solar_df %>%
  group_by(Month) %>%
  summarise(MonthClose = last(Close), .groups = "drop") %>%
  mutate(MonthlyReturn = (MonthClose / lag(MonthClose) - 1) * 100) %>%
  filter(!is.na(MonthlyReturn))

mu_r  <- mean(monthly_close$MonthlyReturn)
sig_r <- sd(monthly_close$MonthlyReturn)

p_b2 <- ggplot(monthly_close, aes(x = MonthlyReturn)) +
  geom_histogram(aes(y = after_stat(density)), bins = 18,
                 fill = "#4daf4a", color = "white", alpha = 0.82) +
  stat_function(fun = dnorm, args = list(mean = mu_r, sd = sig_r),
                color = "red", linewidth = 1.1) +
  labs(title    = "Monthly Returns Distribution \u2014 SOLARINDS",
       subtitle = sprintf("Mean = %.2f%%  |  SD = %.2f%%", mu_r, sig_r),
       x = "Monthly Return (%)", y = "Density") +
  theme_minimal(base_size = 12)

ggsave("plots/B2_monthly_returns_hist.png", p_b2, dpi = 150, width = 10, height = 6)
cat("Saved: plots/B2_monthly_returns_hist.png\n")

# B3: Monthly Average Volume
monthly_vol <- solar_df %>%
  group_by(Month) %>%
  summarise(AvgVolume = mean(Volume, na.rm = TRUE), .groups = "drop")

top3_vol <- monthly_vol %>% arrange(desc(AvgVolume)) %>% head(3)
cat("\n--- Top 3 Months by Average Trading Volume ---\n")
print(top3_vol)

p_b3 <- ggplot(monthly_vol, aes(x = Month, y = AvgVolume / 1e5)) +
  geom_col(fill = "#ff7f0e", alpha = 0.88, width = 25) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  labs(title    = "Monthly Average Trading Volume \u2014 SOLARINDS",
       subtitle = "Volume in Lakh shares per day",
       x = "Month", y = "Average Daily Volume (Lakh shares)") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("plots/B3_monthly_volume.png", p_b3, dpi = 150, width = 10, height = 6)
cat("Saved: plots/B3_monthly_volume.png\n")

# B4: Year-wise Boxplot of Daily Returns
solar_df <- solar_df %>%
  mutate(DailyRet = (Close / lag(Close) - 1) * 100,
         Year     = as.factor(year(Date)))

p_b4 <- ggplot(solar_df %>% filter(!is.na(DailyRet), is.finite(DailyRet)),
               aes(x = Year, y = DailyRet, fill = Year)) +
  geom_boxplot(outlier.size = 0.9, outlier.alpha = 0.6, alpha = 0.82) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  labs(title    = "Year-wise Daily Returns Distribution \u2014 SOLARINDS",
       subtitle = "One box per calendar year | Dashed line at zero",
       x = "Calendar Year", y = "Daily Return (%)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

ggsave("plots/B4_yearwise_boxplot.png", p_b4, dpi = 150, width = 10, height = 6)
cat("Saved: plots/B4_yearwise_boxplot.png\n")

# ============================================================
# PART C: TECHNICAL INDICATORS
# ============================================================

cat("\n=== PART C: TECHNICAL INDICATORS ===\n\n")

# C1: Moving Averages
solar_df <- solar_df %>%
  mutate(
    SMA20 = as.numeric(SMA(Adjusted, n = 20)),
    SMA50 = as.numeric(SMA(Adjusted, n = 50)),
    EMA20 = as.numeric(EMA(Adjusted, n = 20))
  )

crosses <- solar_df %>%
  filter(!is.na(SMA20), !is.na(SMA50)) %>%
  mutate(
    prev_diff   = lag(SMA20 - SMA50),
    curr_diff   = SMA20 - SMA50,
    GoldenCross = !is.na(prev_diff) & prev_diff < 0 & curr_diff >= 0,
    DeathCross  = !is.na(prev_diff) & prev_diff > 0 & curr_diff <= 0
  )

golden_dates <- crosses %>% filter(GoldenCross) %>% select(Date, Price = Adjusted)
death_dates  <- crosses %>% filter(DeathCross)  %>% select(Date, Price = Adjusted)

cat("--- Golden Cross Events (SMA20 crosses above SMA50) ---\n")
if (nrow(golden_dates) == 0) cat("  None detected.\n") else print(golden_dates)
cat("--- Death Cross Events (SMA20 crosses below SMA50) ---\n")
if (nrow(death_dates)  == 0) cat("  None detected.\n") else print(death_dates)

ma_df <- solar_df %>% filter(!is.na(SMA20))

p_c1 <- ggplot(ma_df, aes(x = Date)) +
  geom_line(aes(y = Adjusted, color = "Adjusted Close"), linewidth = 0.45, alpha = 0.75) +
  geom_line(aes(y = EMA20,    color = "EMA-20"),          linewidth = 0.85) +
  geom_line(aes(y = SMA20,    color = "SMA-20"),          linewidth = 0.85) +
  geom_line(aes(y = SMA50,    color = "SMA-50"),          linewidth = 0.85) +
  scale_color_manual(
    values = c("Adjusted Close" = "grey62", "SMA-20" = "#1f77b4",
               "SMA-50"         = "#d62728", "EMA-20" = "#2ca02c"),
    breaks = c("Adjusted Close", "SMA-20", "SMA-50", "EMA-20")
  ) +
  labs(title    = "Moving Averages \u2014 SOLARINDS",
       subtitle = "SMA-20 (blue), SMA-50 (red), EMA-20 (green) | \u25b2 Golden Cross | \u25bc Death Cross",
       x = "Date", y = "Price (\u20b9)", color = "Series") +
  theme_minimal(base_size = 12)

if (nrow(golden_dates) > 0)
  p_c1 <- p_c1 +
    geom_point(data = golden_dates, aes(x = Date, y = Price),
               color = "goldenrod", shape = 24, size = 4, inherit.aes = FALSE)

if (nrow(death_dates) > 0)
  p_c1 <- p_c1 +
    geom_point(data = death_dates, aes(x = Date, y = Price),
               color = "black", shape = 25, size = 4, inherit.aes = FALSE)

ggsave("plots/C1_moving_averages.png", p_c1, dpi = 150, width = 10, height = 6)
cat("Saved: plots/C1_moving_averages.png\n")

# C2: Bollinger Bands (20-day, 2-sigma)
solar_df <- solar_df %>%
  mutate(
    BB_Mid   = as.numeric(SMA(Close, n = 20)),
    BB_SD    = as.numeric(rollapply(Close, width = 20, FUN = sd,
                                    fill = NA, align = "right")),
    BB_Upper = BB_Mid + 2 * BB_SD,
    BB_Lower = BB_Mid - 2 * BB_SD,
    BB_Signal = case_when(
      Close > BB_Upper ~ "Above Upper",
      Close < BB_Lower ~ "Below Lower",
      TRUE             ~ "Within Bands"
    )
  )

above_count <- sum(solar_df$BB_Signal == "Above Upper", na.rm = TRUE)
below_count <- sum(solar_df$BB_Signal == "Below Lower", na.rm = TRUE)
cat(sprintf("\nBollinger Band breaches:\n  Above Upper Band: %d days\n  Below Lower Band: %d days\n",
            above_count, below_count))

bb_df <- solar_df %>% filter(!is.na(BB_Mid))

p_c2 <- ggplot(bb_df, aes(x = Date)) +
  geom_ribbon(aes(ymin = BB_Lower, ymax = BB_Upper),
              fill = "steelblue", alpha = 0.18) +
  geom_line(aes(y = BB_Upper), color = "steelblue", linetype = "dotted", linewidth = 0.6) +
  geom_line(aes(y = BB_Lower), color = "steelblue", linetype = "dotted", linewidth = 0.6) +
  geom_line(aes(y = BB_Mid),   color = "steelblue", linetype = "dashed", linewidth = 0.7) +
  geom_line(aes(y = Close),    color = "black",     linewidth = 0.6) +
  geom_point(data = bb_df %>% filter(BB_Signal == "Above Upper"),
             aes(x = Date, y = Close), color = "red",  size = 1.3) +
  geom_point(data = bb_df %>% filter(BB_Signal == "Below Lower"),
             aes(x = Date, y = Close), color = "blue", size = 1.3) +
  labs(title    = "Bollinger Bands (20-day, 2\u03c3) \u2014 SOLARINDS",
       subtitle = sprintf("Red \u25cf above upper band (%d days) | Blue \u25cf below lower band (%d days)",
                          above_count, below_count),
       x = "Date", y = "Price (\u20b9)") +
  theme_minimal(base_size = 12)

ggsave("plots/C2_bollinger_bands.png", p_c2, dpi = 150, width = 10, height = 6)
cat("Saved: plots/C2_bollinger_bands.png\n")

# C3: RSI (14-day)
solar_df <- solar_df %>%
  mutate(RSI14 = as.numeric(RSI(Close, n = 14)))

rsi_df <- solar_df %>% filter(!is.na(RSI14))

# Detect crossover events: first day RSI enters overbought or oversold territory
rsi_events <- rsi_df %>%
  mutate(
    prev_RSI     = lag(RSI14),
    CrossAbove70 = !is.na(prev_RSI) & prev_RSI <= 70 & RSI14 > 70,
    CrossBelow30 = !is.na(prev_RSI) & prev_RSI >= 30 & RSI14 < 30
  ) %>%
  filter(CrossAbove70 | CrossBelow30) %>%
  mutate(
    Signal      = ifelse(CrossAbove70, "Overbought (>70)", "Oversold (<30)"),
    FwdReturn10 = (lead(Close, 10) - Close) / Close * 100,
    Direction   = case_when(
      is.na(FwdReturn10) ~ "N/A",
      FwdReturn10 > 1    ~ "Up",
      FwdReturn10 < -1   ~ "Down",
      TRUE               ~ "Flat"
    )
  ) %>%
  select(Date, RSI = RSI14, Price = Close, Signal, FwdReturn_10d = FwdReturn10, Direction)

cat("\n--- RSI Signal Crossover Events ---\n")
print(as.data.frame(rsi_events))

# RSI plot: pmax/pmin avoids visual gaps in shaded regions
p_c3 <- ggplot(rsi_df, aes(x = Date, y = RSI14)) +
  geom_ribbon(aes(ymin = 70, ymax = pmax(RSI14, 70)), fill = "red",  alpha = 0.20) +
  geom_ribbon(aes(ymin = pmin(RSI14, 30), ymax = 30), fill = "dodgerblue", alpha = 0.20) +
  geom_line(color = "#9467bd", linewidth = 0.7) +
  geom_hline(yintercept = 70, color = "red",         linetype = "dashed", linewidth = 0.8) +
  geom_hline(yintercept = 30, color = "dodgerblue",  linetype = "dashed", linewidth = 0.8) +
  geom_hline(yintercept = 50, color = "grey50",      linetype = "dotted") +
  annotate("text", x = min(rsi_df$Date) + 20, y = 73,
           label = "Overbought (70)", hjust = 0, size = 3.1, color = "red") +
  annotate("text", x = min(rsi_df$Date) + 20, y = 27,
           label = "Oversold (30)", hjust = 0, size = 3.1, color = "dodgerblue") +
  scale_y_continuous(limits = c(0, 100), breaks = c(0, 30, 50, 70, 100)) +
  labs(title = "14-day RSI \u2014 SOLARINDS", x = "Date", y = "RSI") +
  theme_minimal(base_size = 12)

ggsave("plots/C3_rsi.png", p_c3, dpi = 150, width = 10, height = 6)
cat("Saved: plots/C3_rsi.png\n")

# ============================================================
# PART D: RETURNS AND RISK ANALYSIS
# ============================================================

cat("\n=== PART D: RETURNS AND RISK ANALYSIS ===\n\n")

# D1: Daily Log Returns and Volatility
solar_df <- solar_df %>%
  mutate(LogReturn = log(Adjusted / lag(Adjusted)))

log_ret_clean <- solar_df %>%
  filter(!is.na(LogReturn), is.finite(LogReturn))

ann_vol <- sd(log_ret_clean$LogReturn) * sqrt(252)
ann_ret <- mean(log_ret_clean$LogReturn) * 252
sharpe  <- (ann_ret - 0.06) / ann_vol

cat(sprintf("Annualised Return:     %.4f  (%.2f%%)\n", ann_ret, ann_ret * 100))
cat(sprintf("Annualised Volatility: %.4f  (%.2f%%)\n", ann_vol, ann_vol * 100))
cat(sprintf("Sharpe Ratio:          %.4f\n\n", sharpe))

top5    <- log_ret_clean %>% arrange(desc(LogReturn)) %>%
  head(5) %>% mutate(Return_pct = round(LogReturn * 100, 3)) %>% select(Date, Return_pct)
bottom5 <- log_ret_clean %>% arrange(LogReturn) %>%
  head(5) %>% mutate(Return_pct = round(LogReturn * 100, 3)) %>% select(Date, Return_pct)

cat("--- Top 5 Single-day Log Returns ---\n");    print(top5)
cat("--- Bottom 5 Single-day Log Returns ---\n"); print(bottom5)

# 30-day rolling annualised volatility
solar_df <- solar_df %>%
  mutate(RollingVol30 = as.numeric(
    rollapply(LogReturn, width = 30, FUN = sd, fill = NA, align = "right")
  ) * sqrt(252) * 100)

p_d1 <- ggplot(solar_df %>% filter(!is.na(RollingVol30)), aes(x = Date, y = RollingVol30)) +
  geom_line(color = "#e377c2", linewidth = 0.75) +
  geom_smooth(method = "loess", span = 0.25, se = FALSE,
              color = "grey30", linetype = "dashed", linewidth = 0.7) +
  labs(title    = "30-day Rolling Annualised Volatility \u2014 SOLARINDS",
       subtitle = "Dashed line: LOESS smoothed trend",
       x = "Date", y = "Annualised Volatility (%)") +
  theme_minimal(base_size = 12)

ggsave("plots/D1_rolling_volatility.png", p_d1, dpi = 150, width = 10, height = 6)
cat("Saved: plots/D1_rolling_volatility.png\n")

# D2: Drawdown Analysis
solar_df <- solar_df %>%
  mutate(
    CumMax   = cummax(replace(Adjusted, is.na(Adjusted), -Inf)),
    Drawdown = (Adjusted - CumMax) / CumMax * 100
  )

max_dd      <- min(solar_df$Drawdown, na.rm = TRUE)
trough_idx  <- which.min(solar_df$Drawdown)
trough_date <- solar_df$Date[trough_idx]
peak_price  <- solar_df$CumMax[trough_idx]

peak_candidates <- which(solar_df$Adjusted >= peak_price * 0.9999 &
                           solar_df$Date < trough_date)
peak_date <- if (length(peak_candidates) > 0)
  solar_df$Date[max(peak_candidates)] else NA

recovery_df   <- solar_df %>% filter(Date > trough_date, Adjusted >= peak_price)
recovery_date <- if (nrow(recovery_df) > 0) recovery_df$Date[1] else NA

cat(sprintf("\nMaximum Drawdown: %.2f%%\n", max_dd))
cat(sprintf("Peak Date:        %s  (Price: \u20b9%.2f)\n", as.character(peak_date), peak_price))
cat(sprintf("Trough Date:      %s\n", as.character(trough_date)))
cat(sprintf("Recovery Date:    %s\n\n",
            ifelse(is.na(recovery_date), "Not yet recovered within sample period",
                   as.character(recovery_date))))

# Build drawdown plot conditionally
p_d2 <- ggplot(solar_df %>% filter(!is.na(Drawdown)), aes(x = Date, y = Drawdown)) +
  geom_area(fill = "#d62728", alpha = 0.45) +
  geom_line(color = "#d62728", linewidth = 0.65) +
  labs(title    = "Drawdown from All-Time High \u2014 SOLARINDS",
       subtitle = sprintf("Max Drawdown: %.2f%%  |  Peak: %s  |  Trough: %s",
                          max_dd, as.character(peak_date), as.character(trough_date)),
       x = "Date", y = "Drawdown (%)") +
  theme_minimal(base_size = 12)

if (!is.na(peak_date))
  p_d2 <- p_d2 +
    geom_vline(xintercept = as.numeric(peak_date),
               color = "darkgreen", linetype = "dashed", linewidth = 0.8) +
    annotate("text", x = peak_date, y = max_dd * 0.5,
             label = "Peak", color = "darkgreen", hjust = -0.15, size = 3)

if (!is.na(trough_date))
  p_d2 <- p_d2 +
    geom_vline(xintercept = as.numeric(trough_date),
               color = "black", linetype = "dashed", linewidth = 0.8) +
    annotate("text", x = trough_date, y = max_dd * 0.5,
             label = "Trough", color = "black", hjust = -0.15, size = 3)

ggsave("plots/D2_drawdown.png", p_d2, dpi = 150, width = 10, height = 6)
cat("Saved: plots/D2_drawdown.png\n")

# Nifty 50 Drawdown Comparison
getSymbols("^NSEI", from = "2023-04-01", to = "2026-03-31",
           src = "yahoo", auto.assign = TRUE)

nifty_df <- data.frame(
  Date     = index(NSEI),
  Adjusted = as.numeric(Ad(NSEI))
) %>%
  filter(!is.na(Adjusted)) %>%
  mutate(
    CumMax_N   = cummax(Adjusted),
    Drawdown_N = (Adjusted - CumMax_N) / CumMax_N * 100
  )

nifty_max_dd <- min(nifty_df$Drawdown_N, na.rm = TRUE)
cat(sprintf("Nifty 50 Max Drawdown (same period): %.2f%%\n", nifty_max_dd))
cat(sprintf("SOLARINDS Max Drawdown:              %.2f%%\n", max_dd))
cat(sprintf("Relative differential:               %.2f pp (SOLARINDS deeper than Nifty)\n",
            max_dd - nifty_max_dd))

# ============================================================
# PART E: TREND FORECASTING
# ============================================================

cat("\n=== PART E: TREND FORECASTING ===\n\n")

# E1: Stationarity Test
adj_ts <- na.omit(solar_df$Adjusted)

cat("--- ADF Test on Adjusted Close (Level) ---\n")
cat("H0: Series has a unit root (non-stationary)\n")
adf_level <- adf.test(adj_ts)
print(adf_level)
cat(sprintf("Conclusion: %s (p-value = %.4f)\n\n",
            ifelse(adf_level$p.value < 0.05, "STATIONARY", "NON-STATIONARY"),
            adf_level$p.value))

adj_diff <- diff(adj_ts)
cat("--- ADF Test on First-Differenced Series ---\n")
adf_diff <- adf.test(adj_diff)
print(adf_diff)
cat(sprintf("Conclusion: %s (p-value = %.4f)\n\n",
            ifelse(adf_diff$p.value < 0.05, "STATIONARY", "NON-STATIONARY"),
            adf_diff$p.value))

# E2: ARIMA Forecasting
cat("--- Fitting ARIMA model via auto.arima ---\n")
arima_model <- auto.arima(adj_ts, seasonal = FALSE,
                           stepwise = FALSE, approximation = FALSE,
                           ic = "aicc")
print(summary(arima_model))

p_ord <- arima_model$arma[1]   # AR order p
d_ord <- arima_model$arma[6]   # differencing d
q_ord <- arima_model$arma[2]   # MA order q
cat(sprintf("Selected model: ARIMA(%d,%d,%d)\n\n", p_ord, d_ord, q_ord))

# 30-day forecast
fc      <- forecast(arima_model, h = 30, level = c(80, 95))
last_date   <- max(solar_df$Date, na.rm = TRUE)
future_all  <- seq(last_date + 1, by = "day", length.out = 90)
future_biz  <- future_all[!weekdays(future_all) %in% c("Saturday", "Sunday")]
future_biz  <- head(future_biz, 30)

fc_df <- data.frame(
  Date = future_biz,
  Mean = as.numeric(fc$mean)[seq_len(length(future_biz))],
  Lo80 = as.numeric(fc$lower[, 1])[seq_len(length(future_biz))],
  Hi80 = as.numeric(fc$upper[, 1])[seq_len(length(future_biz))],
  Lo95 = as.numeric(fc$lower[, 2])[seq_len(length(future_biz))],
  Hi95 = as.numeric(fc$upper[, 2])[seq_len(length(future_biz))]
)

hist_plot_df <- solar_df %>%
  filter(!is.na(Adjusted)) %>%
  tail(120) %>%
  select(Date, Price = Adjusted)

p_e2_fc <- ggplot() +
  geom_line(data = hist_plot_df,
            aes(x = Date, y = Price), color = "black", linewidth = 0.7) +
  geom_ribbon(data = fc_df, aes(x = Date, ymin = Lo95, ymax = Hi95),
              fill = "#1f77b4", alpha = 0.18) +
  geom_ribbon(data = fc_df, aes(x = Date, ymin = Lo80, ymax = Hi80),
              fill = "#1f77b4", alpha = 0.32) +
  geom_line(data = fc_df, aes(x = Date, y = Mean),
            color = "#1f77b4", linewidth = 1.1, linetype = "dashed") +
  labs(title    = sprintf("ARIMA(%d,%d,%d) 30-day Forecast \u2014 SOLARINDS",
                          p_ord, d_ord, q_ord),
       subtitle = "Shaded: 80% CI (dark blue) and 95% CI (light blue)",
       x = "Date", y = "Adjusted Close (\u20b9)") +
  theme_minimal(base_size = 12)

ggsave("plots/E2_arima_forecast.png", p_e2_fc, dpi = 150, width = 10, height = 6)
cat("Saved: plots/E2_arima_forecast.png\n")

# Residual diagnostics
resid_vals <- as.numeric(resid(arima_model))
resid_df   <- data.frame(Index = seq_along(resid_vals), Residual = resid_vals)

p_resid <- ggplot(resid_df, aes(x = Index, y = Residual)) +
  geom_line(color = "steelblue", linewidth = 0.5) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(title = "ARIMA Model Residuals \u2014 SOLARINDS",
       x = "Observation Index", y = "Residual") +
  theme_minimal(base_size = 12)

ggsave("plots/E2_residuals.png", p_resid, dpi = 150, width = 10, height = 6)
cat("Saved: plots/E2_residuals.png\n")

# ACF of residuals (required by assignment)
p_acf <- ggAcf(resid_vals, lag.max = 30) +
  labs(title = "ACF of ARIMA Residuals \u2014 SOLARINDS",
       x = "Lag", y = "ACF") +
  theme_minimal(base_size = 12)

ggsave("plots/E2_acf_residuals.png", p_acf, dpi = 150, width = 10, height = 6)
cat("Saved: plots/E2_acf_residuals.png\n")

# Ljung-Box test
lb_test <- Box.test(resid_vals, lag = 20, type = "Ljung-Box")
cat(sprintf("\nLjung-Box Test (lag=20): statistic = %.4f,  p-value = %.4f\n",
            lb_test$statistic, lb_test$p.value))
cat(ifelse(lb_test$p.value > 0.05,
           "Residuals resemble white noise — ARIMA fit is adequate.\n",
           "Residuals contain autocorrelation — model may need refinement.\n"))

# Forecast direction summary
fc_direction <- ifelse(as.numeric(fc$mean[30]) > tail(adj_ts, 1),
                       "UPWARD", "DOWNWARD or SIDEWAYS")
cat(sprintf("\nForecast direction (30-day): %s\n", fc_direction))
cat(sprintf("Point forecast at day 30: \u20b9%.2f  (current: \u20b9%.2f)\n",
            as.numeric(fc$mean[30]), tail(adj_ts, 1)))

cat("\n========================================================\n")
cat("All outputs saved. Check plots/ folder and SOLARINDS_report.md\n")
cat("========================================================\n")
