# AI Assistance Declaration: I used Muse (Muse Spark 1.3) for drafting the
# first version of this test file, for comments, and for ideas for checks.
# I verified outputs using hand calculation and before/after comparison in R.
# All final calculations are done by myself. I am responsible for the
# accuracy and originality of this work.
# Student: Maryam Alyasin
# Course: BDA400, Assignment 6
# Date: 29 November 2026
# Repository: TechnicalAnalysis / Assignment6

# Test file for Assignment 6 - Portfolio Dashboard data check
# ----------------------------------------------------------
# A NON-Shiny verification script: it checks the indicator functions
# the dashboard uses and fetches real AAPL data the way the app does.
# It does NOT start the Shiny app. Run it before running the app.
#
# How to run: set the working directory to the Assignment6 folder
# (Session > Set Working Directory > To Source File Location),
# then run in the Console:
#   source("test_app_data.R")
#
# Part (a) re-runs the Assignment 5 hand-check values (from
# test_indicators.R in Assignment5) for the five indicators the
# dashboard uses: sma, ema, macd, stdev, rsi. Prints [PASS] or [FAIL]
# for each check, and "ALL TESTS PASSED" only if every check passed.
#
# Part (b) fetches AAPL from Yahoo Finance for 2023-01-01 to
# 2023-07-01 (the defaults in the app), builds the same SMA / RSI /
# MACD / signal columns the app builds, and prints a summary. The
# fetch is wrapped in tryCatch, so a network failure prints a clear
# message instead of crashing.

library(quantmod)

# The indicator functions (copied from Assignment 5, see indicators.R)
source("indicators.R")

# Same SMA padding helper as in app.R: sma() returns one value per
# window, so pad with (period - 1) leading NAs to line the values up
# with the price dates. Returns all NAs if the data is shorter than
# the period.
pad_sma <- function(x, period) {
  if (is.na(period) || period < 1 || length(x) < period) {
    return(rep(NA_real_, length(x)))
  }
  c(rep(NA_real_, period - 1), sma(x, period))
}

all_passed <- TRUE

# Print [PASS] or [FAIL] for one test and remember failures.
check <- function(name, passed) {
  if (isTRUE(passed)) {
    cat("[PASS]", name, "\n")
  } else {
    cat("[FAIL]", name, "\n")
    all_passed <<- FALSE
  }
}

# Compare two numeric vectors that may contain NA values:
# same length, NA in the same positions, and the non-NA entries
# within 'tolerance' of each other (largest absolute difference).
check_na_vector <- function(result, expected, tolerance = 1e-6) {
  if (length(result) != length(expected)) {
    return(FALSE)
  }
  if (!identical(is.na(result), is.na(expected))) {
    return(FALSE)
  }
  keep <- !is.na(expected)
  if (!any(keep)) {
    return(TRUE)
  }
  max(abs(result[keep] - expected[keep])) <= tolerance
}

# Run an expression and return its error message
# (or NA if the expression did not produce an error).
error_message <- function(expr) {
  tryCatch(
    {
      expr
      NA_character_
    },
    error = function(e) conditionMessage(e)
  )
}

cat("Assignment 6 - testing the indicators the dashboard uses\n")
cat("========================================================\n\n")

# --- Part (a): regression checks (exact values from Assignment 5) ---

# 1. Simple Moving Average (sma)
data1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
sma_expected <- c(12.333333, 15.666667, 17.666667, 20, 21.666667, 23.666667, 23.333333)
check("sma example (period 3)",
      isTRUE(all.equal(sma(data1, 3), sma_expected, tolerance = 1e-6)))
check("sma error when data is shorter than the period",
      identical(error_message(sma(c(1, 2), 3)),
                "Data length should be greater than or equal to the period"))

# 2. Exponential Moving Average (ema)
ema_expected <- c(10, 11, 13, 16.5, 17.25, 19.625, 22.3125, 23.15625, 22.078125)
check("ema example (period 3)",
      isTRUE(all.equal(ema(data1, 3), ema_expected, tolerance = 1e-6)))

# 3. MACD
data2 <- c(100, 105, 110, 115, 120, 125, 130)
macd_result <- macd(data2, short_period = 3, long_period = 5, signal_period = 2)
# Expected values are written to 7 decimals (the files show the
# 6 decimals R prints) so the 1e-6 check below is comfortable.
check("macd line",
      isTRUE(all.equal(macd_result$macd_line,
                       c(0, 0.8333333, 1.8055556, 2.6620370, 3.3371914, 3.8393776, 4.2002100),
                       tolerance = 1e-6)))
check("macd signal line",
      isTRUE(all.equal(macd_result$signal_line,
                       c(0, 0.5555556, 1.3888889, 2.2376543, 2.9706790, 3.5498114, 3.9834105),
                       tolerance = 1e-6)))
check("macd histogram",
      isTRUE(all.equal(macd_result$histogram,
                       c(0, 0.2777778, 0.4166667, 0.4243827, 0.3665123, 0.2895662, 0.2167996),
                       tolerance = 1e-6)))

# 4. Standard deviation (stdev) - population SD, NOT R's sd()
check("stdev example (population standard deviation)",
      isTRUE(all.equal(stdev(data1), 4.946629, tolerance = 1e-6)))

# 5. Relative Strength Index (rsi)
data3 <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
rsi_expected <- c(NA, NA, NA, NA, NA, 50.5263, 68.9256, 71.8352, 78.2108, 66.8597)
check("rsi example (period 5)",
      check_na_vector(rsi(data3, 5), rsi_expected, tolerance = 1e-3))

cat("\n")
if (all_passed) {
  cat("ALL TESTS PASSED\n")
} else {
  cat("SOME TESTS FAILED - see the [FAIL] lines above\n")
}

# --- Part (b): live data check (AAPL, 2023-01-01 to 2023-07-01) ---

cat("\n--- Live data check: AAPL, 2023-01-01 to 2023-07-01 ---\n")

aapl_xts <- tryCatch({
  x <- quantmod::getSymbols("AAPL", src = "yahoo",
                            from = "2023-01-01", to = "2023-07-01",
                            auto.assign = FALSE)
  if (is.null(x) || nrow(x) == 0) {
    stop("Yahoo Finance returned no rows for AAPL.")
  }
  x
}, error = function(e) {
  cat("Could not fetch AAPL data from Yahoo Finance:",
      conditionMessage(e), "\n")
  cat("Check your internet connection and run this file again.\n")
  cat("The indicator checks in part (a) above are not affected.\n")
  NULL
})

if (!is.null(aapl_xts)) {
  # Same conversion as in app.R: xts to a data.frame with a Date column
  aapl <- data.frame(
    Date   = as.Date(zoo::index(aapl_xts)),
    Open   = as.numeric(quantmod::Op(aapl_xts)),
    High   = as.numeric(quantmod::Hi(aapl_xts)),
    Low    = as.numeric(quantmod::Lo(aapl_xts)),
    Close  = as.numeric(quantmod::Cl(aapl_xts)),
    Volume = as.numeric(quantmod::Vo(aapl_xts))
  )

  cat("Rows fetched:", nrow(aapl), "\n")
  cat("Date range:", as.character(min(aapl$Date)), "to",
      as.character(max(aapl$Date)), "\n")
  cat("First Close:", aapl$Close[1],
      " Last Close:", aapl$Close[nrow(aapl)], "\n")
  cat("Standard deviation of Close (population, stdev()):",
      round(stdev(aapl$Close), 2), "\n")

  # Same indicator columns as the app builds
  sma20 <- pad_sma(aapl$Close, 20)
  sma50 <- pad_sma(aapl$Close, 50)
  rsi14 <- rsi(aapl$Close, 14)
  macd_aapl <- macd(aapl$Close, short_period = 12, long_period = 26,
                    signal_period = 9)

  cat("\nSMA(20) - first 6 values (leading NAs are expected):\n")
  print(head(sma20, 6))
  cat("SMA(20) - last 6 values:\n")
  print(tail(sma20, 6))
  cat("SMA(50) - first 6 values (leading NAs are expected):\n")
  print(head(sma50, 6))
  cat("SMA(50) - last 6 values:\n")
  print(tail(sma50, 6))
  cat("RSI(14) - first 6 values (leading NAs are expected):\n")
  print(head(rsi14, 6))
  cat("RSI(14) - last 6 values:\n")
  print(tail(rsi14, 6))
  cat("MACD line - first 6 values:\n")
  print(head(macd_aapl$macd_line, 6))
  cat("MACD line - last 6 values:\n")
  print(tail(macd_aapl$macd_line, 6))
  cat("MACD signal line - last 6 values:\n")
  print(tail(macd_aapl$signal_line, 6))
  cat("MACD histogram - last 6 values:\n")
  print(tail(macd_aapl$histogram, 6))

  # Same trading rule as the app: Buy when short MA > long MA,
  # Sell when short MA < long MA, Hold otherwise.
  signal <- rep("Hold", nrow(aapl))
  both <- !is.na(sma20) & !is.na(sma50)
  signal[both & (sma20 > sma50)] <- "Buy"
  signal[both & (sma20 < sma50)] <- "Sell"

  cat("\nSignal counts (from the first day both moving averages are available):\n")
  cat("Buy days:", sum(signal[both] == "Buy"),
      " Sell days:", sum(signal[both] == "Sell"),
      " Hold days:", sum(signal[both] == "Hold"), "\n")
  cat("Latest signal (", as.character(aapl$Date[nrow(aapl)]), "): ",
      signal[nrow(aapl)], "\n", sep = "")
}
