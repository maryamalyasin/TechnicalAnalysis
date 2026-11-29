# AI Assistance Declaration: I used Muse (Muse Spark 1.3) for drafting the
# first version of this app, for comments, and for ideas for checks.
# I verified outputs using hand calculation and before/after comparison in R.
# All final calculations are done by myself. I am responsible for the
# accuracy and originality of this work.
# Student: Maryam Alyasin
# Course: BDA400, Assignment 6
# Date: 29 November 2026
# Repository: TechnicalAnalysis / Assignment6

# Assignment 6 - Portfolio Dashboard (R Shiny)
# =============================================
# Third stage of the Technical Analysis project (Assignments 2, 5, 6):
# an interactive dashboard that fetches stock data from Yahoo Finance,
# draws line / candlestick / area charts, overlays the Assignment 5
# indicators (moving averages, RSI, MACD), and marks Buy / Sell signals
# from a moving-average crossover rule on the chart.
#
# How to run: in RStudio, open app.R and click "Run App".
# The app runs from its own folder: it sources indicators.R from the
# same folder (Assignment6), so keep app.R and indicators.R together.
#
# Packages needed (install once if needed):
#   install.packages(c("shiny", "ggplot2", "quantmod"))

# --- Packages ---
library(shiny)
library(ggplot2)
library(quantmod)

# --- Assignment 5 indicator functions ---
# sma(), ema(), macd(), rsi() and stdev() live in indicators.R
# (copied from Assignment 5, where they were verified by hand check).
source("indicators.R")

# --- Helper: pad a short sma() result with leading NAs ---
# sma() returns one value per window, so its result is (period - 1)
# values shorter than the input. Padding with (period - 1) leading NAs
# lines each SMA value up with the LAST day of its window, i.e. with
# the correct price date. If the data is shorter than the period,
# sma() would stop with an error, so return all NAs instead - this
# happens for Weekly / Monthly data, where there are fewer bars than
# the long MA period (50).
pad_sma <- function(x, period) {
  if (is.na(period) || period < 1 || length(x) < period) {
    return(rep(NA_real_, length(x)))
  }
  c(rep(NA_real_, period - 1), sma(x, period))
}

# ============================
# UI
# ============================
ui <- fluidPage(

  titlePanel("Portfolio Dashboard - Technical Analysis (Assignment 6)"),

  sidebarLayout(
    sidebarPanel(
      # Step 1: stock symbol (the Assignment 2 portfolio)
      selectInput("symbol", "Select Stock Symbol:",
                  choices = c("AAPL", "MSFT", "GOOGL", "AMZN", "NVDA"),
                  selected = "AAPL"),

      # Step 2: date range (defaults from the instructions)
      dateRangeInput("date_range", "Select Date Range:",
                     start = "2023-01-01", end = "2023-07-01"),

      # Step 2: time frame
      selectInput("time_frame", "Select Time Frame:",
                  choices = c("Daily", "Weekly", "Monthly")),

      # Step 2: chart type
      selectInput("chart_type", "Select Chart Type:",
                  choices = c("Line", "Candlestick", "Area")),

      # Step 3: turn each indicator on / off
      checkboxGroupInput("technical_indicators", "Technical Indicators:",
                         choices = c("Moving Averages", "RSI", "MACD"),
                         selected = c("Moving Averages", "RSI", "MACD")),

      # Step 4: trading-rule parameters (short vs long moving average)
      numericInput("short_ma", "Short MA Period:",
                   value = 20, min = 2, max = 200, step = 1),
      numericInput("long_ma", "Long MA Period:",
                   value = 50, min = 2, max = 200, step = 1),

      # RSI parameter
      numericInput("rsi_period", "RSI Period:",
                   value = 14, min = 2, max = 100, step = 1)
    ),

    mainPanel(
      # Friendly error message when the Yahoo Finance fetch fails
      div(style = "color: red; font-weight: bold;",
          textOutput("fetch_error")),

      # Price chart (Step 2) with MA overlay and signal markers
      plotOutput("stock_chart"),

      # RSI panel (Step 3) - shown only when RSI is ticked
      conditionalPanel(
        condition = "input.technical_indicators && input.technical_indicators.indexOf('RSI') > -1",
        plotOutput("rsi_chart")
      ),

      # MACD panel (Step 3) - shown only when MACD is ticked
      conditionalPanel(
        condition = "input.technical_indicators && input.technical_indicators.indexOf('MACD') > -1",
        plotOutput("macd_chart")
      ),

      # Step 4: trading signals
      h4("Trading Signals"),
      verbatimTextOutput("signal_summary"),
      h4("Most Recent Signals"),
      tableOutput("signal_table")
    )
  )
)

# ============================
# Server
# ============================
server <- function(input, output) {

  # ---------- Step 1: Data Collection and Setup ----------
  # Fetch the raw daily data from Yahoo Finance. This reactive only
  # depends on the symbol and the date range, so changing the time
  # frame does NOT re-download the data - it only re-aggregates it.
  # Returns a list: $xts (the xts object, or NULL) and $error (a
  # message, or NULL). The tryCatch keeps a failed fetch from crashing
  # the app: the UI shows a friendly error message instead.
  raw_data <- reactive({
    req(input$symbol, input$date_range)

    tryCatch({
      xts_data <- quantmod::getSymbols(input$symbol,
                                        src = "yahoo",
                                        from = input$date_range[1],
                                        to = input$date_range[2],
                                        auto.assign = FALSE)
      if (is.null(xts_data) || nrow(xts_data) == 0) {
        stop("Yahoo Finance returned no rows for this symbol and date range.")
      }
      list(xts = xts_data, error = NULL)
    }, error = function(e) {
      list(xts = NULL,
           error = paste("Could not fetch data from Yahoo Finance:",
                         conditionMessage(e),
                         "Check your internet connection and try again."))
    })
  })

  # Apply the selected time frame and convert to a data.frame.
  # The conversion to Weekly / Monthly happens on the xts object
  # BEFORE converting to a data.frame, so the OHLC values stay correct:
  # a weekly bar's Open is the first day's open, its High the highest
  # high, its Low the lowest low, its Close the last day's close, and
  # its Volume the total volume of the week.
  stock_data <- reactive({
    fetched <- raw_data()
    if (!is.null(fetched$error)) {
      return(list(data = NULL, error = fetched$error))
    }

    xts_data <- fetched$xts
    if (input$time_frame == "Weekly") {
      xts_data <- quantmod::to.weekly(xts_data)
    } else if (input$time_frame == "Monthly") {
      xts_data <- quantmod::to.monthly(xts_data)
    }

    df <- data.frame(
      Date   = as.Date(zoo::index(xts_data)),
      Open   = as.numeric(quantmod::Op(xts_data)),
      High   = as.numeric(quantmod::Hi(xts_data)),
      Low    = as.numeric(quantmod::Lo(xts_data)),
      Close  = as.numeric(quantmod::Cl(xts_data)),
      Volume = as.numeric(quantmod::Vo(xts_data))
    )
    list(data = df, error = NULL)
  })

  # Friendly error message shown above the chart when the fetch fails.
  output$fetch_error <- renderText({
    stock_data()$error
  })

  # Sidebar periods, guarded: if a field is empty or below 2 (e.g. the
  # user cleared the box), fall back to the defaults so the app does
  # not crash.
  periods <- reactive({
    short_p <- input$short_ma
    long_p <- input$long_ma
    rsi_p <- input$rsi_period
    if (is.null(short_p) || is.na(short_p) || short_p < 2) short_p <- 20
    if (is.null(long_p) || is.na(long_p) || long_p < 2) long_p <- 50
    if (is.null(rsi_p) || is.na(rsi_p) || rsi_p < 2) rsi_p <- 14
    list(short = short_p, long = long_p, rsi = rsi_p)
  })

  # ---------- Steps 3 and 4: indicators and trading signals ----------
  # Adds the SMA, RSI and MACD columns and the Buy / Sell / Hold signal
  # to the price data.
  analysis_data <- reactive({
    df <- stock_data()$data
    req(df)

    # Moving averages (Assignment 5 sma(), padded to full length)
    df$ShortMA <- pad_sma(df$Close, periods()$short)
    df$LongMA <- pad_sma(df$Close, periods()$long)

    # RSI (Assignment 5 rsi(), already full-length with leading NAs)
    df$RSI <- rsi(df$Close, periods()$rsi)

    # MACD (Assignment 5 macd(), full-length line, signal and histogram)
    macd_result <- macd(df$Close, short_period = 12, long_period = 26,
                        signal_period = 9)
    df$MACD <- macd_result$macd_line
    df$MACDSignal <- macd_result$signal_line
    df$MACDHist <- macd_result$histogram

    # Trading rule: moving-average crossover (Step 4 of the instructions).
    # Buy when the short MA is above the long MA, Sell when it is below,
    # Hold otherwise (including when either MA is not available yet).
    df$Signal <- "Hold"
    both_ma <- !is.na(df$ShortMA) & !is.na(df$LongMA)
    df$Signal[both_ma & (df$ShortMA > df$LongMA)] <- "Buy"
    df$Signal[both_ma & (df$ShortMA < df$LongMA)] <- "Sell"

    # Signal-change points: only the days where the signal CHANGES from
    # the previous day (plus the first day both MAs exist) are marked.
    # Labelling every bar would be unreadable: the chart would be
    # covered in overlapping Buy / Sell / Hold labels.
    df$IsChange <- FALSE
    valid_rows <- which(both_ma)
    if (length(valid_rows) > 0) {
      df$IsChange[valid_rows[1]] <- TRUE
      for (i in valid_rows[-1]) {
        if (df$Signal[i] != df$Signal[i - 1]) {
          df$IsChange[i] <- TRUE
        }
      }
    }

    df
  })

  # ---------- Step 2: Visualizing Stock Data ----------
  output$stock_chart <- renderPlot({
    df <- analysis_data()
    req(df)

    short_label <- paste0("Short MA (", periods()$short, ")")
    long_label <- paste0("Long MA (", periods()$long, ")")

    # Base chart, by chart type
    if (input$chart_type == "Candlestick") {
      # Candlesticks are drawn manually: ggplot2 has no candlestick
      # geom. geom_segment draws the wick (Low to High); geom_rect
      # draws the body (Open to Close), green when Close >= Open
      # (price up) and red otherwise.
      df$Direction <- ifelse(df$Close >= df$Open, "Up", "Down")
      # Half-width of a candle body, in days (wider for weekly/monthly)
      half_width <- switch(input$time_frame,
                           "Daily" = 0.4, "Weekly" = 2, "Monthly" = 8)
      p <- ggplot(df, aes(x = Date)) +
        geom_segment(aes(xend = Date, y = Low, yend = High),
                     colour = "black") +
        geom_rect(aes(xmin = Date - half_width, xmax = Date + half_width,
                      ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                      fill = Direction)) +
        scale_fill_manual(values = c("Up" = "darkgreen", "Down" = "red"))
    } else if (input$chart_type == "Area") {
      p <- ggplot(df, aes(x = Date, y = Close)) +
        geom_area(fill = "lightblue", alpha = 0.6) +
        geom_line(aes(colour = "Close"))
    } else {  # Line
      p <- ggplot(df, aes(x = Date, y = Close)) +
        geom_line(aes(colour = "Close"))
    }

    p <- p + labs(title = paste(input$symbol, "Stock Price -",
                                input$time_frame),
                  x = "Date", y = "Price") +
      theme_minimal()

    # ---------- Step 3: Overlay Technical Indicators ----------
    # Moving averages as two geom_line layers (the instructions'
    # geom_ma() does not exist in ggplot2, so the Assignment 5 sma()
    # values are plotted directly). na.rm = TRUE skips the leading NAs
    # where the MA is not available yet.
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p + geom_line(aes(x = Date, y = ShortMA, colour = short_label),
                         na.rm = TRUE) +
        geom_line(aes(x = Date, y = LongMA, colour = long_label),
                  na.rm = TRUE)
    }

    # ---------- Step 4: Trading rules and annotations ----------
    # Annotate ONLY the signal-change points that are Buy or Sell
    # (Hold produces no marker). A green upward triangle + "Buy" label
    # marks a change to Buy; a red downward triangle + "Sell" label
    # marks a change to Sell.
    annot <- df[df$IsChange & df$Signal %in% c("Buy", "Sell"), ]
    buy_points <- annot[annot$Signal == "Buy", ]
    sell_points <- annot[annot$Signal == "Sell", ]
    if (nrow(buy_points) > 0) {
      p <- p + geom_point(data = buy_points, aes(x = Date, y = Close),
                          shape = 17, colour = "darkgreen", size = 3)
    }
    if (nrow(sell_points) > 0) {
      p <- p + geom_point(data = sell_points, aes(x = Date, y = Close),
                          shape = 25, fill = "red", colour = "red", size = 3)
    }
    if (nrow(annot) > 0) {
      p <- p + geom_text(data = annot,
                         aes(x = Date, y = Close, label = Signal),
                         vjust = -1.5, size = 3.5, show.legend = FALSE)
    }

    # One colour scale for the legend: the Close line and the two
    # moving averages. Values that are not drawn (e.g. "Close" on a
    # candlestick chart) simply do not appear in the legend.
    line_colours <- c("Close" = "steelblue")
    if ("Moving Averages" %in% input$technical_indicators) {
      line_colours[short_label] <- "blue"
      line_colours[long_label] <- "orange"
    }
    p <- p + scale_colour_manual(values = line_colours, name = "Series")

    p
  })

  # ---------- Step 3 (continued): RSI panel ----------
  # A separate chart below the price chart (the instructions'
  # geom_rsi() does not exist in ggplot2). RSI runs from 0 to 100,
  # with dashed lines at 70 (overbought) and 30 (oversold).
  output$rsi_chart <- renderPlot({
    df <- analysis_data()
    req(df)
    ggplot(df, aes(x = Date, y = RSI)) +
      geom_line(colour = "purple", na.rm = TRUE) +
      geom_hline(yintercept = c(70, 30), linetype = "dashed",
                 colour = "red") +
      ylim(0, 100) +
      labs(title = paste0("RSI (", periods()$rsi, ")"),
           x = "Date", y = "RSI") +
      theme_minimal()
  })

  # ---------- Step 3 (continued): MACD panel ----------
  # A separate chart below the price chart (the instructions'
  # geom_macd() does not exist in ggplot2): histogram bars, MACD line
  # and signal line, all from the Assignment 5 macd().
  output$macd_chart <- renderPlot({
    df <- analysis_data()
    req(df)
    ggplot(df, aes(x = Date)) +
      geom_col(aes(y = MACDHist), fill = "grey", na.rm = TRUE) +
      geom_line(aes(y = MACD, colour = "MACD"), na.rm = TRUE) +
      geom_line(aes(y = MACDSignal, colour = "Signal"), na.rm = TRUE) +
      scale_colour_manual(values = c("MACD" = "blue", "Signal" = "red")) +
      labs(title = "MACD (12, 26, 9)", x = "Date", y = "MACD") +
      theme_minimal()
  })

  # ---------- Step 4 (continued): signal summary ----------
  # Latest signal and counts of Buy / Sell / Hold days. Counts cover
  # only the days where both moving averages are available.
  output$signal_summary <- renderText({
    df <- analysis_data()
    req(df)

    valid <- !is.na(df$ShortMA) & !is.na(df$LongMA)
    n_buy <- sum(df$Signal[valid] == "Buy")
    n_sell <- sum(df$Signal[valid] == "Sell")
    n_hold <- sum(df$Signal[valid] == "Hold")
    latest <- df[nrow(df), ]

    if (valid[nrow(df)]) {
      latest_text <- paste0("Latest signal (", latest$Date, "): ",
                            latest$Signal,
                            "  |  Close: ", round(latest$Close, 2),
                            "  |  Short MA (", periods()$short, "): ",
                            round(latest$ShortMA, 2),
                            "  |  Long MA (", periods()$long, "): ",
                            round(latest$LongMA, 2))
    } else {
      latest_text <- paste0("Latest signal: not enough data yet for the long MA (",
                            periods()$long, ") - need at least ",
                            periods()$long, " bars.")
    }

    paste(
      paste0("Symbol: ", input$symbol, "  |  Bars: ", nrow(df),
             "  |  Date range: ", min(df$Date), " to ", max(df$Date)),
      latest_text,
      paste0("Signal counts (from the first day both moving averages are available): ",
             "Buy = ", n_buy, ", Sell = ", n_sell, ", Hold = ", n_hold),
      paste0("Standard deviation of Close (population, Assignment 5 stdev()): ",
             round(stdev(df$Close), 2)),
      sep = "\n"
    )
  })

  # ---------- Step 4 (continued): most recent signals ----------
  output$signal_table <- renderTable({
    df <- analysis_data()
    req(df)
    recent <- tail(df[, c("Date", "Close", "ShortMA", "LongMA", "Signal")], 10)
    # renderTable() prints a Date column as its raw number (days since
    # 1970-01-01), so format it as text first (e.g. "2023-06-30").
    recent$Date <- format(recent$Date, "%Y-%m-%d")
    recent$Close <- round(recent$Close, 2)
    recent$ShortMA <- round(recent$ShortMA, 2)
    recent$LongMA <- round(recent$LongMA, 2)
    colnames(recent) <- c("Date", "Close", "Short MA", "Long MA", "Signal")
    recent
  })
}

# ---------- Run the app ----------
# In RStudio: open app.R and click "Run App".
shinyApp(ui, server)
