# Install the packages once if they are missing
for (p in c("quantmod", "TTR")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}

source("stock_functions.R")

# Step 1: read the portfolio
symbols <- read_portfolio("portfolio.txt")
print(symbols)

# Step 2: load the data, one data frame for each symbol
stocks <- load_stock_data("portfolio.txt")
for (s in names(stocks)) assign(s, stocks[[s]])
str(stocks, max.level = 1)

# Step 3: calculate the statistics
stats <- calculate_all_statistics(stocks, window = 20)
print(stats)

# Step 4: display the data
display_stock_data(stocks)

# Step 5: visualizations
plot_all_stocks(stocks, window = 20)
plot_mean_close(stats)
