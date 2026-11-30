# run_examples.R

for (f in c("sma", "ema", "macd", "stdev", "linreg", "rsi", "stoch_rsi", "crossover", "crossunder")) {
  source(paste0(f, ".R"))
}

data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
cat("SMA, period 3:\n");  print(sma(data, period = 3))
cat("\nEMA, period 3:\n"); print(ema(data, period = 3))

cat("\nMACD:\n")
print(macd(c(100, 105, 110, 115, 120, 125, 130), short_period = 3, long_period = 5, signal_period = 2))

cat("\nStandard deviation:\n"); print(stdev(data))

cat("\nLinear regression, length 5, offset 0:\n")
print(linreg(data, regressionLength = 5, regressionOffset = 0))

prices <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
cat("\nRSI, period 5:\n"); print(rsi(prices, period = 5))

cat("\nStochastic RSI, period 3, k 2, d 2:\n")
print(stoch_rsi(prices, period = 3, k_period = 2, d_period = 2))

arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
cat("\nCrossover:\n");  print(crossover(arr1, arr2))
cat("\nCrossunder:\n"); print(crossunder(arr1, arr2))
