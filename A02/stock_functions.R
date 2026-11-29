# stock_functions.R

library(quantmod)
library(TTR)

# Read the stock symbols from portfolio.txt, one symbol per line
read_portfolio <- function(file = "portfolio.txt") {
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols[symbols != ""]
}

# Import data for every symbol with quantmod and return a named list of data frames
load_stock_data <- function(file = "portfolio.txt",
                            from = Sys.Date() - 365,
                            to = Sys.Date()) {
  symbols <- read_portfolio(file)
  stocks <- list()
  for (s in symbols) {
    x <- tryCatch(
      getSymbols(s, src = "yahoo", from = from, to = to, auto.assign = FALSE),
      error = function(e) {
        message("Could not load ", s, ": ", conditionMessage(e))
        NULL
      }
    )
    if (!is.null(x)) {
      df <- data.frame(Date = index(x), coredata(x))
      names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
      stocks[[s]] <- df
    }
  }
  if (length(stocks) == 0) stop("No stock data could be loaded. Check your internet connection.")
  stocks
}

# Most frequent closing price, rounded to 2 decimals
get_mode <- function(x) {
  x <- round(x[!is.na(x)], 2)
  u <- unique(x)
  u[which.max(tabulate(match(x, u)))]
}

# Statistics for one stock data frame, based on the Close price
calculate_statistics <- function(df, window = 20) {
  close <- df$Close
  data.frame(
    Mean = round(mean(close, na.rm = TRUE), 2),
    Median = round(median(close, na.rm = TRUE), 2),
    Mode = get_mode(close),
    StdDev = round(sd(close, na.rm = TRUE), 2),
    MovingAvg = round(tail(SMA(close, n = window), 1), 2),
    Window = window
  )
}

# Statistics for every stock, combined into one table
calculate_all_statistics <- function(stocks, window = 20) {
  rows <- lapply(names(stocks), function(s) {
    cbind(Symbol = s, calculate_statistics(stocks[[s]], window))
  })
  do.call(rbind, rows)
}

# Display the first and last rows of every stock
display_stock_data <- function(stocks, n = 5) {
  for (s in names(stocks)) {
    cat("\n====", s, "====\n")
    cat("Rows:", nrow(stocks[[s]]), "\n")
    print(head(stocks[[s]], n))
    print(tail(stocks[[s]], n))
  }
}

# Line chart of the Close price with its moving average
plot_stock <- function(df, symbol, window = 20) {
  ma <- SMA(df$Close, n = window)
  plot(df$Date, df$Close, type = "l", col = "steelblue", lwd = 2,
       xlab = "Date", ylab = "Close price", main = paste(symbol, "Close and", window, "day moving average"))
  lines(df$Date, ma, col = "red", lwd = 2)
  legend("topleft", legend = c("Close", paste(window, "day MA")),
         col = c("steelblue", "red"), lty = 1, lwd = 2, bty = "n")
}

# One chart for each stock, shown together
plot_all_stocks <- function(stocks, window = 20) {
  old <- par(mfrow = c(ceiling(length(stocks) / 2), 2))
  on.exit(par(old))
  for (s in names(stocks)) plot_stock(stocks[[s]], s, window)
}

# Bar chart comparing the mean close of each stock
plot_mean_close <- function(stats) {
  barplot(stats$Mean, names.arg = stats$Symbol, col = "steelblue",
          ylab = "Mean close price", main = "Mean close price by stock")
}
