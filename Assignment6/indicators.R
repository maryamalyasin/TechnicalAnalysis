# AI Assistance Declaration: I used Muse (Muse Spark 1.3) for drafting the
# first version of this function, for comments, and for ideas for checks.
# I verified outputs using hand calculation and before/after comparison in R.
# All final calculations are done by myself. I am responsible for the
# accuracy and originality of this work.
# Student: Maryam Alyasin
# Course: BDA400, Assignment 6
# Date: 29 November 2026
# Repository: TechnicalAnalysis / Assignment6

# Assignment 6 - Indicator functions (reused from Assignment 5)
# ------------------------------------------------------------
# These are the Assignment 5 indicator functions, copied here unchanged:
# sma, ema, macd, rsi and stdev. In Assignment 5 they were implemented
# in base R only (no libraries, and R's sd() was not used) and verified
# against hand calculations - all 23 checks in test_indicators.R passed
# (see Appendix_Hand_Check.md in Assignment5). Assignment 6 reuses them
# instead of writing new ones, so the dashboard uses the same tested
# calculations. The other Assignment 5 functions (linreg, stoch_rsi,
# crossover, crossunder) are not needed for this dashboard, so they are
# not copied here.
#
# How the dashboard uses them (see app.R):
#   sma()   - short and long moving averages on the price chart, and the
#             Buy / Sell / Hold trading rule (short MA vs long MA)
#   ema()   - used inside macd()
#   macd()  - MACD line, signal line and histogram in the MACD panel
#   rsi()   - RSI values in the RSI panel
#   stdev() - standard deviation of the Close prices in the summary
#
# NOTE ON sma(): sma() returns one value per window, so its result is
# (period - 1) values SHORTER than the input. The dashboard pads it with
# (period - 1) leading NAs (see pad_sma() in app.R) so each SMA value
# lines up with the last day of its window. rsi() and macd() already
# return full-length results, so they need no padding.

# Simple Moving Average (SMA)
# ---------------------------
# The SMA is the average of a set of data points over a specified period,
# giving equal weight to each data point. It smooths out short-term
# fluctuations and helps identify the trend in a time series.
# Formula: SMA = (sum of all data points over the period) / (number of
# data points in the period)
#
# Implemented in BASE R ONLY, following the template and pseudocode in the
# Assignment 5 instructions. No library functions are used.

sma <- function(data, period) {
  # Check if the length of data is less than the specified period
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  # Initialize a vector to store the SMA values
  sma_values <- numeric(length(data) - period + 1)

  # Calculate SMA for each window of 'period' data points
  for (i in 1:(length(data) - period + 1)) {
    # Current window of 'period' data points
    current_window <- data[i:(i + period - 1)]
    # Mean of the current window: sum of the window divided by the period
    sma_values[i] <- sum(current_window) / period
  }

  return(sma_values)
}

# Example from the instructions:
# data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# sma_result <- sma(data, period = 3)
# print(sma_result)
# Expected output:
# [1] 12.333333 15.666667 17.666667 20.000000 21.666667 23.666667 23.333333
#
# Hand check of the first three values:
#   window 1: (10 + 12 + 15) / 3 = 37 / 3 = 12.333333
#   window 2: (12 + 15 + 20) / 3 = 47 / 3 = 15.666667
#   window 3: (15 + 20 + 18) / 3 = 53 / 3 = 17.666667
# The result has 9 - 3 + 1 = 7 values (one per window).

# Exponential Moving Average (EMA)
# --------------------------------
# The EMA gives greater weight to recent data points, so it reacts faster
# to recent price movements than the SMA.
# Formula: EMA(i) = (Price(i) - EMA(i-1)) * multiplier + EMA(i-1)
# where multiplier = 2 / (period + 1), and EMA(1) = Price(1).
#
# Implemented in BASE R ONLY, following the template and pseudocode in the
# Assignment 5 instructions. No library functions are used.

ema <- function(data, period) {
  # Calculate the multiplier for EMA
  multiplier <- 2 / (period + 1)

  # Initialize an empty array to store EMA values
  ema_values <- numeric(length(data))

  # Loop through the data array
  for (i in 1:length(data)) {
    # Calculate EMA for the first data point
    if (i == 1) {
      ema_values[i] <- data[i]
    } else {
      # Calculate EMA for subsequent data points
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }

  return(ema_values)
}

# Example from the instructions:
# data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# ema_result <- ema(data, period = 3)
# print(ema_result)
# Expected output:
# [1] 10.000000 11.000000 13.000000 16.500000 17.250000 19.625000 22.312500
# [8] 23.156250 22.078125
#
# Hand check (multiplier = 2 / (3 + 1) = 0.5):
#   EMA(1) = 10
#   EMA(2) = (12 - 10) * 0.5 + 10 = 11
#   EMA(3) = (15 - 11) * 0.5 + 11 = 13
# The result has the same length as the data (9 values).

# Moving Average Convergence Divergence (MACD)
# --------------------------------------------
# MACD = short-term EMA - long-term EMA. A signal line (an EMA of the
# MACD line) and a histogram (MACD line - signal line) complete it.
# Positive MACD values suggest bullish momentum, negative values bearish.
#
# Implemented in BASE R ONLY, following the template and pseudocode in the
# Assignment 5 instructions. No library functions are used.
#
# NOTE: this function uses ema(), which is defined above in this file,
# so no extra sourcing is needed.

macd <- function(data, short_period, long_period, signal_period) {
  # Calculate the short-term and long-term exponential moving averages (EMA)
  short_ema <- ema(data, short_period)
  long_ema <- ema(data, long_period)

  # Calculate the MACD line (the difference between short_ema and long_ema)
  macd_line <- short_ema - long_ema

  # Calculate the signal line (EMA of the MACD line)
  signal_line <- ema(macd_line, signal_period)

  # Calculate the histogram (the difference between the MACD line and the signal line)
  histogram <- macd_line - signal_line

  # Return the MACD line, signal line, and histogram as a list
  result <- list(macd_line = macd_line,
                 signal_line = signal_line,
                 histogram = histogram)
  return(result)
}

# Example from the instructions:
# data <- c(100, 105, 110, 115, 120, 125, 130)
# macd_result <- macd(data, short_period = 3, long_period = 5, signal_period = 2)
# print(macd_result)
# Expected output:
# $macd_line
# [1] 0.000000 0.833333 1.805556 2.662037 3.337191 3.839378 4.200210
# $signal_line
# [1] 0.000000 0.555556 1.388889 2.237654 2.970679 3.549811 3.983410
# $histogram
# [1] 0.000000 0.277778 0.416667 0.424383 0.366512 0.289566 0.216800
#
# Hand check of the first values:
#   short EMA (period 3, multiplier 0.5): 100, 102.5, 106.25, ...
#   long EMA (period 5, multiplier 1/3): 100, 101.666667, 104.444444, ...
#   MACD line: 100 - 100 = 0; 102.5 - 101.666667 = 0.833333;
#              106.25 - 104.444444 = 1.805556
#   Signal line (EMA of the MACD line, period 2, multiplier 2/3):
#              0; (0.833333 - 0) * 2/3 + 0 = 0.555556;
#              (1.805556 - 0.555556) * 2/3 + 0.555556 = 1.388889

# Standard Deviation (stdev)
# ---------------------------
# Measures how far the data points spread out from their mean.
# Formula: sigma = sqrt( sum((x_i - mean)^2) / n )
# NOTE: the variance here is divided by n (the number of data points),
# NOT by n - 1. This is the POPULATION standard deviation, exactly as
# the pseudocode in the instructions says.
# R's built-in sd() divides by n - 1, so it gives a different (larger)
# answer and must NOT be used here. It is also a shortcut the
# instructions do not allow for this implementation.
#
# Implemented in BASE R ONLY, following the template and pseudocode in the
# Assignment 5 instructions. No library functions are used.

stdev <- function(data) {
  # Calculate the mean of the data
  mean_value <- sum(data) / length(data)

  # Calculate the differences between the data points and the mean
  diff_values <- data - mean_value

  # Calculate the squared differences
  squared_diff <- diff_values * diff_values

  # Calculate the variance (mean of squared differences)
  variance <- sum(squared_diff) / length(squared_diff)

  # Calculate the standard deviation (square root of the variance)
  standard_deviation <- sqrt(variance)

  return(standard_deviation)
}

# Example from the instructions:
# data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# stdev_result <- stdev(data)
# print(stdev_result)
# Expected output:
# [1] 4.946629
#
# Hand check:
#   mean = (10 + 12 + 15 + 20 + 18 + 22 + 25 + 24 + 21) / 9 = 167 / 9
#        = 18.555556
#   squared differences: 73.197531, 42.975309, 12.641975, 2.086420,
#        0.308642, 11.864198, 41.530864, 29.641975, 5.975309
#   sum of squared differences = 220.222222
#   variance = 220.222222 / 9 = 24.469136
#   standard deviation = sqrt(24.469136) = 4.946629
#
# Contrast: R's sd(data) divides by n - 1 = 8 instead of 9, giving
# sd(data) = 5.246692. That is the SAMPLE standard deviation, not the
# population standard deviation the instructions ask for.

# Relative Strength Index (RSI)
# ----------------------------
# A momentum oscillator (0-100) that measures the speed and change of
# price movements. RSI = 100 - (100 / (1 + RS)), where RS = average gain
# / average loss. Above 70 is usually "overbought", below 30 "oversold".
# The averages use Wilder's smoothing: each new average keeps
# (period - 1) / period of the old average and adds 1 / period of the
# newest gain or loss.
#
# Implemented in BASE R ONLY, following the template and pseudocode in the
# Assignment 5 instructions. No library functions are used.

rsi <- function(data, period) {
  # Calculate the differences between consecutive data points
  diff_values <- diff(data)

  # Initialize two vectors to store the gains and losses
  # A gain is a positive difference, a loss is the size of a negative
  # difference; the other side is 0 in each position.
  gains <- pmax(diff_values, 0)
  losses <- pmax(-diff_values, 0)

  # Calculate the average gains and average losses
  # (mean of the first 'period' gains and losses)
  avg_gain <- mean(gains[1:period])
  avg_loss <- mean(losses[1:period])

  # Initialize the RSI vector with NA values
  # (there is no RSI value until 'period' differences have been seen)
  rsi_values <- rep(NA, length(data))

  # Calculate RSI values using the Wilder's smoothing method.
  # NOTE (R only): the pseudocode loop "for i = (period + 1) to
  # length of data" is empty when period >= length(data). In R,
  # (period + 1):length(data) would count BACKWARDS in that case, so the
  # loop is guarded: it only runs when there is at least one value to
  # calculate. This does not change any result the pseudocode defines.
  if (period < length(data)) {
    for (i in (period + 1):length(data)) {
      avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
      avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
      # If there were no losses at all, RS is infinite and RSI is 100.
      if (avg_loss == 0) {
        rsi_values[i] <- 100
      } else {
        rs <- avg_gain / avg_loss
        rsi_values[i] <- 100 - (100 / (1 + rs))
      }
    }
  }

  return(rsi_values)
}

# Example from the instructions:
# data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
# rsi_result <- rsi(data, period = 5)
# print(rsi_result)
# Expected output:
#  [1]       NA       NA       NA       NA       NA 50.5263 68.9256 71.8352
#  [9] 78.2108 66.8597
#
# Hand check:
#   differences: 5, -2, 7, -3, -3, 9, 2, 5, -3
#   gains:  5, 0, 7, 0, 0, 9, 2, 5, 0
#   losses: 0, 2, 0, 3, 3, 0, 0, 0, 3
#   average gain of the first 5 = (5 + 0 + 7 + 0 + 0) / 5 = 2.4
#   average loss of the first 5 = (0 + 2 + 0 + 3 + 3) / 5 = 1.6
#   i = 6: avg_gain = (2.4 * 4 + 0) / 5 = 1.92
#          avg_loss = (1.6 * 4 + 3) / 5 = 1.88
#          RS = 1.92 / 1.88 = 1.021277, RSI = 100 - 100 / 2.021277 = 50.5263
#   i = 7: avg_gain = (1.92 * 4 + 9) / 5 = 3.336
#          avg_loss = (1.88 * 4 + 0) / 5 = 1.504
#          RS = 3.336 / 1.504 = 2.218085, RSI = 68.9256
