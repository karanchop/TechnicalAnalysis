# Portfolio Dashboard

# Step 1: Data collection and setup

# Install any missing packages, then load them
for (p in c("shiny", "ggplot2", "quantmod")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(shiny)
library(ggplot2)
library(quantmod)

# The stock symbols come from portfolio.txt, the file made in Assignment 2
portfolio <- if (file.exists("portfolio.txt")) {
  trimws(readLines("portfolio.txt", warn = FALSE))
} else {
  c("AAPL", "MSFT", "GOOGL", "AMZN", "TSLA")
}
portfolio <- portfolio[portfolio != ""]

# Keep only the Open, High, Low, Close and Volume columns, with plain names
tidy_ohlc <- function(x) {
  colnames(x) <- sub("^.*\\.", "", colnames(x))
  x[, c("Open", "High", "Low", "Close", "Volume")]
}

# Data source: Yahoo Finance through quantmod.
# It fetches extra history before the start date so the moving averages
# already have values on the first day shown.
fetch_stock_data <- function(symbol, start_date, end_date) {
  x <- tryCatch(
    getSymbols(symbol, src = "yahoo", from = as.Date(start_date) - 400,
               to = as.Date(end_date) + 1, auto.assign = FALSE),
    error = function(e) NULL
  )
  if (is.null(x) || nrow(x) == 0) return(NULL)
  tidy_ohlc(x)
}

# Fallback if the download fails: made up prices, clearly labelled on the chart
make_sample_data <- function(symbol, start_date, end_date) {
  set.seed(sum(utf8ToInt(symbol)))
  days <- seq(as.Date(start_date) - 400, as.Date(end_date), by = "day")
  days <- days[!format(days, "%u") %in% c("6", "7")]
  close <- 100 + cumsum(rnorm(length(days), 0.1, 2))
  open <- c(close[1], head(close, -1)) + rnorm(length(days), 0, 0.5)
  high <- pmax(open, close) + runif(length(days), 0.2, 1.5)
  low <- pmin(open, close) - runif(length(days), 0.2, 1.5)
  x <- xts::xts(cbind(Open = open, High = high, Low = low, Close = close,
                      Volume = round(runif(length(days), 1e6, 5e6))), order.by = days)
  tidy_ohlc(x)
}

# Change the time frame: Daily stays as it is, Weekly and Monthly combine the bars
change_timeframe <- function(x, time_frame) {
  if (time_frame == "Daily") return(x)
  period <- if (time_frame == "Weekly") "weeks" else "months"
  tidy_ohlc(xts::to.period(x, period = period, indexAt = "firstof", OHLC = TRUE))
}

# Turn the xts object into a data frame that ggplot2 can use
to_df <- function(x) {
  data.frame(Date = as.Date(index(x)), coredata(x))
}

# Step 3: Technical indicators (Moving Averages, RSI and MACD)

# Run an indicator, and return NA instead of an error when there is too little data
safe_indicator <- function(expr, n) {
  out <- tryCatch(expr, error = function(e) rep(NA_real_, n))
  out
}

add_indicators <- function(df, short_n, long_n) {
  n <- nrow(df)
  df$MA_short <- safe_indicator(as.numeric(TTR::SMA(df$Close, n = short_n)), n)
  df$MA_long <- safe_indicator(as.numeric(TTR::SMA(df$Close, n = long_n)), n)
  df$RSI <- safe_indicator(as.numeric(TTR::RSI(df$Close, n = 14)), n)
  m <- tryCatch(TTR::MACD(df$Close, nFast = 12, nSlow = 26, nSig = 9),
                error = function(e) NULL)
  df$MACD <- if (is.null(m)) NA_real_ else as.numeric(m[, "macd"])
  df$Signal_line <- if (is.null(m)) NA_real_ else as.numeric(m[, "signal"])
  df$Histogram <- df$MACD - df$Signal_line
  df
}

# Step 4: Trading rules
# Buy when the short MA crosses above the long MA.
# Sell when the short MA crosses below the long MA.
# Hold on every other bar.
add_signals <- function(df) {
  prev_short <- c(NA, head(df$MA_short, -1))
  prev_long <- c(NA, head(df$MA_long, -1))
  have_all <- !is.na(df$MA_short) & !is.na(df$MA_long) & !is.na(prev_short) & !is.na(prev_long)
  buy <- have_all & df$MA_short > df$MA_long & prev_short <= prev_long
  sell <- have_all & df$MA_short < df$MA_long & prev_short >= prev_long
  df$Signal <- ifelse(buy, "Buy", ifelse(sell, "Sell", "Hold"))
  df
}

# Step 2 and 3: Charts

price_chart <- function(df, chart_type, time_frame, symbol, show_ma, short_n, long_n,
                        show_signals, show_hold, is_sample) {
  p <- ggplot(df, aes(x = Date))

  # Chart types: line, area or candlestick
  if (chart_type == "Line") {
    p <- p + geom_line(aes(y = Close), colour = "#1f4e79", linewidth = 0.8)
  } else if (chart_type == "Area") {
    df$Floor <- min(df$Close, na.rm = TRUE) * 0.98
    p <- p + geom_ribbon(data = df, aes(ymin = Floor, ymax = Close), fill = "#9ecae1", alpha = 0.6) +
      geom_line(aes(y = Close), colour = "#1f4e79", linewidth = 0.8)
  } else {
    width <- switch(time_frame, Daily = 0.35, Weekly = 2.5, Monthly = 12)
    df$Direction <- ifelse(df$Close >= df$Open, "Up", "Down")
    p <- p +
      geom_segment(data = df, aes(xend = Date, y = Low, yend = High, colour = Direction)) +
      geom_rect(data = df, aes(xmin = Date - width, xmax = Date + width,
                               ymin = pmin(Open, Close), ymax = pmax(Open, Close), fill = Direction)) +
      scale_colour_manual(values = c(Up = "#2e7d32", Down = "#c62828"), guide = "none") +
      scale_fill_manual(values = c(Up = "#2e7d32", Down = "#c62828"), guide = "none")
  }

  # Moving averages as extra layers, switched on and off by the checkbox
  if (show_ma) {
    p <- p +
      geom_line(aes(y = MA_short), colour = "#ff7f0e", linewidth = 0.9, na.rm = TRUE) +
      geom_line(aes(y = MA_long), colour = "#7b3fa0", linewidth = 0.9, na.rm = TRUE)
  }

  # Annotations: label the bars where the trading rule gives a signal
  if (show_signals) {
    buys <- df[df$Signal == "Buy", ]
    sells <- df[df$Signal == "Sell", ]
    if (nrow(buys) > 0) {
      p <- p +
        geom_point(data = buys, aes(y = Low), shape = 24, fill = "#2e7d32", colour = "#2e7d32", size = 3) +
        geom_text(data = buys, aes(y = Low, label = Signal), vjust = 2.2,
                  colour = "#2e7d32", fontface = "bold", size = 3.5)
    }
    if (nrow(sells) > 0) {
      p <- p +
        geom_point(data = sells, aes(y = High), shape = 25, fill = "#c62828", colour = "#c62828", size = 3) +
        geom_text(data = sells, aes(y = High, label = Signal), vjust = -1.4,
                  colour = "#c62828", fontface = "bold", size = 3.5)
    }
  }
  if (show_hold) {
    holds <- df[df$Signal == "Hold", ]
    p <- p + geom_text(data = holds, aes(y = Close, label = Signal), vjust = -1,
                       colour = "grey50", size = 2.2)
  }

  title <- paste(symbol, time_frame, "price")
  if (is_sample) title <- paste(title, "(SAMPLE DATA, download failed)")
  sub <- if (show_ma) paste0("Orange: ", short_n, " bar moving average. Purple: ", long_n, " bar moving average.") else NULL
  p + labs(title = title, subtitle = sub, x = NULL, y = "Price") + theme_minimal(base_size = 13)
}

rsi_chart <- function(df) {
  ggplot(df, aes(Date, RSI)) +
    geom_hline(yintercept = c(30, 70), linetype = "dashed", colour = "grey50") +
    geom_line(colour = "#1f4e79", linewidth = 0.8, na.rm = TRUE) +
    scale_y_continuous(limits = c(0, 100)) +
    labs(title = "RSI, 14 bars", subtitle = "Above 70 is overbought. Below 30 is oversold.", x = NULL, y = "RSI") +
    theme_minimal(base_size = 13)
}

macd_chart <- function(df) {
  df$Positive <- df$Histogram >= 0
  ggplot(df, aes(Date)) +
    geom_col(aes(y = Histogram, fill = Positive), na.rm = TRUE) +
    geom_line(aes(y = MACD), colour = "#1f4e79", linewidth = 0.8, na.rm = TRUE) +
    geom_line(aes(y = Signal_line), colour = "#ff7f0e", linewidth = 0.8, na.rm = TRUE) +
    scale_fill_manual(values = c("TRUE" = "#a5d6a7", "FALSE" = "#ef9a9a"), guide = "none") +
    labs(title = "MACD, 12 26 9", subtitle = "Blue: MACD line. Orange: signal line. Bars: histogram.", x = NULL, y = "MACD") +
    theme_minimal(base_size = 13)
}

# Step 2: The Shiny app, with the interactive widgets

ui <- fluidPage(
  titlePanel("Portfolio Dashboard"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectizeInput("symbol", "Stock symbol:", choices = portfolio, options = list(create = TRUE)),
      dateRangeInput("date_range", "Select Date Range:",
                     start = Sys.Date() - 365, end = Sys.Date()),
      selectInput("time_frame", "Select Time Frame:", choices = c("Daily", "Weekly", "Monthly")),
      selectInput("chart_type", "Chart Type:", choices = c("Line", "Candlestick", "Area")),
      checkboxGroupInput("technical_indicators", "Technical Indicators:",
                         choices = c("Moving Averages", "RSI", "MACD"), selected = "Moving Averages"),
      numericInput("short_ma", "Short moving average, in bars:", value = 20, min = 2, max = 200),
      numericInput("long_ma", "Long moving average, in bars:", value = 50, min = 3, max = 400),
      checkboxInput("show_signals", "Label Buy and Sell signals", value = TRUE),
      checkboxInput("show_hold", "Also label Hold bars", value = FALSE),
      helpText("Rule: Buy when the short average crosses above the long one,",
               "Sell when it crosses below, otherwise Hold.")
    ),
    mainPanel(
      textOutput("status"),
      plotOutput("stock_chart", height = "420px"),
      conditionalPanel("input.technical_indicators.indexOf('RSI') > -1",
                       plotOutput("rsi_chart", height = "180px")),
      conditionalPanel("input.technical_indicators.indexOf('MACD') > -1",
                       plotOutput("macd_chart", height = "200px")),
      h4("Latest Buy and Sell signals"),
      tableOutput("signal_table")
    )
  )
)

server <- function(input, output, session) {

  # Fetch the data, change the time frame, add indicators and signals, then filter the dates
  stock <- reactive({
    req(input$symbol, input$date_range)
    validate(need(input$date_range[1] < input$date_range[2], "The start date must be before the end date."))
    validate(need(!is.na(input$short_ma) && !is.na(input$long_ma) && input$short_ma < input$long_ma,
                  "The short moving average must be smaller than the long one."))
    symbol <- toupper(trimws(input$symbol))

    raw <- fetch_stock_data(symbol, input$date_range[1], input$date_range[2])
    is_sample <- is.null(raw)
    if (is_sample) {
      showNotification(paste("Could not download", symbol, "from Yahoo Finance. Showing sample data."),
                       type = "warning", duration = 8)
      raw <- make_sample_data(symbol, input$date_range[1], input$date_range[2])
    }

    df <- to_df(change_timeframe(raw, input$time_frame))
    df <- add_signals(add_indicators(df, input$short_ma, input$long_ma))
    df <- df[df$Date >= input$date_range[1] & df$Date <= input$date_range[2], ]
    validate(need(nrow(df) > 1, "There is no data in this date range."))
    list(data = df, symbol = symbol, sample = is_sample)
  })

  output$status <- renderText({
    s <- stock()
    events <- s$data[s$data$Signal != "Hold", ]
    last_row <- tail(s$data, 1)
    trend <- if (is.na(last_row$MA_short) || is.na(last_row$MA_long)) {
      "Not enough data for the moving averages."
    } else if (last_row$MA_short > last_row$MA_long) {
      "The short average is above the long one."
    } else {
      "The short average is below the long one."
    }
    last_signal <- if (nrow(events) == 0) "No Buy or Sell signal in this range." else
      paste0("Last signal: ", tail(events$Signal, 1), " on ", tail(events$Date, 1), ".")
    paste(last_signal, trend)
  })

  output$stock_chart <- renderPlot({
    s <- stock()
    price_chart(s$data, input$chart_type, input$time_frame, s$symbol,
                "Moving Averages" %in% input$technical_indicators,
                input$short_ma, input$long_ma, input$show_signals, input$show_hold, s$sample)
  })

  output$rsi_chart <- renderPlot(rsi_chart(stock()$data))
  output$macd_chart <- renderPlot(macd_chart(stock()$data))

  output$signal_table <- renderTable({
    events <- stock()$data[stock()$data$Signal != "Hold", c("Date", "Close", "Signal")]
    events <- tail(events, 10)
    events$Date <- as.character(events$Date)
    events
  })
}

shinyApp(ui, server)
