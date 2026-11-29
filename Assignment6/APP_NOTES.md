# Assignment 6 — App Notes

Portfolio dashboard (R Shiny) — third stage of the Technical Analysis
project (Assignments 2, 5, 6). Student: Maryam Alyasin, BDA400.
Repository: TechnicalAnalysis / Assignment6.

## Files in this folder

- `app.R` — the Shiny dashboard (UI + server). Open it in RStudio and
  click **Run App**.
- `indicators.R` — the indicator functions the app uses: `sma`, `ema`,
  `macd`, `rsi`, `stdev`, copied unchanged from Assignment 5.
- `test_app_data.R` — a non-Shiny check script (run with
  `source("test_app_data.R")` in the Console). It re-runs the
  Assignment 5 hand-check values for the five indicators and fetches
  real AAPL data the way the app does.
- `BDA400_Assignment_6_-_Technical_Analysis_using_R__Visualization_Phase.pdf`
  — the instruction PDF.

## How to run the app

1. Install the packages once (RStudio Console):
   `install.packages(c("shiny", "ggplot2", "quantmod"))`
2. Set the working directory to this folder (with `app.R` open:
   Session > Set Working Directory > To Source File Location).
3. Open `app.R` and click **Run App** (or run `shiny::runApp()` in
   the Console).
4. Keep `app.R` and `indicators.R` in the same folder — the app
   sources `indicators.R` at the top.

Run `test_app_data.R` first: it checks the indicators against the
hand-check values and shows that the Yahoo Finance fetch works,
before you open the app.

## What each widget does

- **Stock Symbol:** AAPL / MSFT / GOOGL / AMZN / NVDA (the
  Assignment 2 portfolio); default AAPL.
- **Date Range:** default 2023-01-01 to 2023-07-01 (as in the
  instructions).
- **Time Frame:** Daily (data as fetched), Weekly (`to.weekly`),
  Monthly (`to.monthly`).
- **Chart Type:** Line, Candlestick, Area.
- **Technical Indicators:** tick boxes to turn Moving Averages, RSI
  and MACD on/off (all on by default).
- **Short / Long MA Period:** defaults 20 / 50; used for the MA
  lines on the price chart and for the trading rule.
- **RSI Period:** default 14.

## What the app shows

- **Price chart** in the chosen chart type, with the two MA lines
  (when ticked) and green ▲ Buy / red ▼ Sell markers at
  signal-change points.
- **RSI panel** (0–100, dashed lines at 70 and 30) and **MACD panel**
  (MACD line, signal line, histogram bars) — each shown only when its
  box is ticked.
- **Trading Signals summary:** latest signal, Buy / Sell / Hold day
  counts, and the standard deviation of Close.
- **Most Recent Signals table:** the last 10 rows (date, close,
  short MA, long MA, signal).

## Design decisions

- **indicators.R reuses Assignment 5.** The five functions were
  already implemented in base R and verified against hand
  calculations in Assignment 5 (all 23 checks in
  `test_indicators.R` passed). Reusing them means the dashboard uses
  tested calculations instead of new, untested ones. `stdev()` is
  the population standard deviation (divide by n); R's `sd()` is not
  used anywhere.
- **Candlesticks are drawn manually with ggplot2** (`geom_segment`
  for the wicks, Low to High; `geom_rect` for the bodies, Open to
  Close), green when Close >= Open and red otherwise — ggplot2 has
  no candlestick geom.
- **The instructions' `geom_ma()` / `geom_rsi()` / `geom_macd()` do
  not exist in ggplot2** (they come from other packages), so the
  indicators are computed with the Assignment 5 functions and added
  as `geom_line` layers (moving averages on the price chart) and as
  separate panels (RSI, MACD).
- **Only signal-CHANGE points are annotated** (the first day both
  moving averages exist, plus days where the signal changes from the
  previous day). Labelling every bar would cover the chart in
  overlapping labels and be unreadable. Hold produces no marker.
- **SMA alignment:** `sma()` returns one value per window, so its
  result is (period − 1) values shorter than the prices. It is padded
  with (period − 1) leading NAs (`pad_sma()` in `app.R`) so each SMA
  value lines up with the last day of its window. `rsi()` and
  `macd()` already return full-length results, so they need no
  padding.
- **Weekly / Monthly conversion happens on the xts object**
  (`to.weekly()` / `to.monthly()`) before converting to a
  data.frame, so the OHLC values stay correct.
- **The fetch is wrapped in `tryCatch`:** if Yahoo Finance fails,
  the app shows a friendly error message instead of crashing.
- **Trading rule:** Buy when the short MA is above the long MA, Sell
  when it is below, Hold otherwise (including days where either MA
  is not available yet). Signal counts cover only the days where
  both moving averages are available.

## Known limitations

- **Needs internet:** data comes live from Yahoo Finance. If Yahoo
  blocks the request or the connection fails, the app shows an error
  message and no chart.
- Yahoo sometimes limits repeated requests; if the fetch fails, wait
  a little and try again (changing the symbol or the dates retries
  the fetch).
- With a short date range and Weekly / Monthly bars, there may be
  fewer bars than the long MA period (50) — then the long MA and the
  signals are not available until enough bars exist, and the summary
  says so.
- The code was written and checked by careful reading; it has not
  been run in R yet. Run `test_app_data.R` first, then Run App, to
  verify it on your machine.
