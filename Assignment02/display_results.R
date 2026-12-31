# Assignment 2 - Data Display and Visualization

source("stock_analysis.R")

# Function to display imported stock data
display_stock_data <- function(data) {
  for (symbol in names(data)) {
    cat("\nStock:", symbol, "\n")
    print(head(data[[symbol]]))
  }
}

display_stock_data(portfolio_data)

# Combine closing prices for all five stocks
plot_data <- do.call(rbind, lapply(
  names(portfolio_data), function(symbol) {
    data <- portfolio_data[[symbol]]
    
    data.frame(
      Date = data$Date,
      Close = data[[paste0(symbol, ".Close")]],
      Symbol = symbol
    )
  }
))

# Create stock price line chart
price_chart <- ggplot(
  plot_data,
  aes(x = Date, y = Close, color = Symbol)
) +
  geom_line() +
  labs(
    title = "Historical Stock Prices - 2025",
    x = "Date",
    y = "Closing Price (USD)",
    color = "Stock"
  ) +
  theme_minimal()

print(price_chart)

# Save the chart
ggsave("stock_prices.png", price_chart,
       width = 10, height = 6)

# Apple closing price and 20-day moving average
apple_data <- subset(plot_data, Symbol == "AAPL")

apple_data$MA20 <- SMA(apple_data$Close, n = 20)

ma_chart <- ggplot(apple_data, aes(x = Date)) +
  geom_line(aes(y = Close, color = "Closing Price")) +
  geom_line(aes(y = MA20, color = "20-Day MA"),
            na.rm = TRUE) +
  labs(
    title = "Apple Stock - 20-Day Moving Average",
    x = "Date",
    y = "Price (USD)",
    color = "Indicator"
  ) +
  theme_minimal()

print(ma_chart)

ggsave("moving_average.png", ma_chart,
       width = 10, height = 6)