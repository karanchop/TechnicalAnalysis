# test_indicators.R

for (f in c("sma", "ema", "macd", "stdev", "linreg", "rsi", "stoch_rsi", "crossover", "crossunder")) {
  source(paste0(f, ".R"))
}

check <- function(name, ok) cat(if (isTRUE(ok)) "PASS" else "FAIL", ":", name, "\n")
same <- function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-8))

data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

# SMA: compare with base R filter
check("sma matches stats::filter",
      same(sma(data, 3), as.numeric(stats::filter(data, rep(1 / 3, 3), sides = 1))[3:9]))
check("sma output length is n - period + 1", length(sma(data, 4)) == 6)
check("sma errors when data is shorter than period", inherits(try(sma(1:2, 3), silent = TRUE), "try-error"))

# EMA: values worked out by hand with multiplier 0.5
check("ema matches hand calculation",
      same(ema(data, 3)[1:5], c(10, 11, 13, 16.5, 17.25)))
check("ema of a constant series is that constant", same(ema(rep(7, 6), 3), rep(7, 6)))

# MACD: identities
m <- macd(c(100, 105, 110, 115, 120, 125, 130), 3, 5, 2)
check("macd line equals short ema minus long ema",
      same(m$macd_line, ema(c(100, 105, 110, 115, 120, 125, 130), 3) - ema(c(100, 105, 110, 115, 120, 125, 130), 5)))
check("macd histogram equals macd line minus signal", same(m$histogram, m$macd_line - m$signal_line))
check("macd is positive on a rising series", all(m$macd_line[-1] > 0))

# Standard deviation: population formula
check("stdev matches population formula", same(stdev(data), sqrt(mean((data - mean(data))^2))))
check("stdev matches sd() after the n - 1 correction", same(stdev(data), sd(data) * sqrt((length(data) - 1) / length(data))))
check("stdev of equal values is 0", stdev(c(5, 5, 5, 5)) == 0)

# Linear regression: compare with lm on the same points
r <- linreg(data, 5, 0)
pts <- data[max(1, 9 - 5 + 0):min(9, 9 - 0)]
fit <- lm(pts ~ seq_along(pts))
check("linreg slope matches lm", same(r$slope, unname(coef(fit)[2])))
check("linreg intercept matches lm", same(r$intercept, unname(coef(fit)[1])))
check("linreg predicted values match lm", same(r$predicted_values, unname(fitted(fit))))
line <- linreg(2 * (1:10) + 1, 5, 0)
check("linreg finds slope 2 on a perfect line", same(line$slope, 2))
check("linreg errors when length is too big", inherits(try(linreg(1:5, 9, 0), silent = TRUE), "try-error"))
check("linreg errors when offset is not below length", inherits(try(linreg(1:9, 3, 3), silent = TRUE), "try-error"))

# RSI
prices <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
r5 <- rsi(prices, 5)
check("rsi has NA for the first 'period' values", all(is.na(r5[1:5])) && !any(is.na(r5[6:10])))
check("rsi stays between 0 and 100", all(r5[6:10] >= 0 & r5[6:10] <= 100))
ag <- (2.4 * 4 + 0) / 5; al <- (1.6 * 4 + 3) / 5
check("rsi first value matches hand calculation of the pseudocode", same(r5[6], 100 - 100 / (1 + ag / al)))
check("rsi is 100 on a rising series", all(rsi(1:12, 5)[6:12] == 100))
check("rsi returns all NA when data is too short", all(is.na(rsi(1:4, 5))))

# StochRSI
s <- stoch_rsi(prices, 3, 2, 2)
check("stoch_rsi returns k_line and d_line", identical(names(s), c("k_line", "d_line")))
check("stoch_rsi values stay between 0 and 1",
      all(s$k_line[!is.na(s$k_line)] >= 0 & s$k_line[!is.na(s$k_line)] <= 1) &&
      all(s$d_line[!is.na(s$d_line)] >= 0 & s$d_line[!is.na(s$d_line)] <= 1))
check("stoch_rsi runs on the short example from the assignment",
      is.list(stoch_rsi(c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62), 14, 3, 3)))

# Crossover and crossunder: compare with a vectorised version
a1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21); a2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
b1 <- c(5, 8, 12, 9, 4, 3, 7, 10); b2 <- c(6, 7, 8, 8, 6, 5, 6, 8)
vec_over <- function(x, y) { n <- length(x); i <- 2:n
  c("None", ifelse(x[i] > y[i] & x[i - 1] <= y[i - 1], "Up", ifelse(x[i] < y[i] & x[i - 1] >= y[i - 1], "Down", "None"))) }
vec_under <- function(x, y) { n <- length(x); i <- 2:n
  c("None", ifelse(x[i] < y[i] & x[i - 1] >= y[i - 1], "True", "False")) }
check("crossover matches vectorised version (example)", identical(crossover(a1, a2), vec_over(a1, a2)))
check("crossover matches vectorised version (up and down)", identical(crossover(b1, b2), vec_over(b1, b2)))
check("crossover finds Up and Down", all(c("Up", "Down") %in% crossover(b1, b2)))
check("crossunder matches vectorised version", identical(crossunder(b1, b2), vec_under(b1, b2)))
check("crossunder finds a True", "True" %in% crossunder(b1, b2))
check("crossover errors on different lengths", inherits(try(crossover(1:3, 1:4), silent = TRUE), "try-error"))
check("crossunder errors on different lengths", inherits(try(crossunder(1:3, 1:4), silent = TRUE), "try-error"))
