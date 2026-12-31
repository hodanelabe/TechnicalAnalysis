# Assignment 2 - Technical Analysis using R

library(quantmod)
library(TTR)
library(ggplot2)

# Function to import stock data
load_stock_data <- function(file = "portfolio.txt") {
  symbols <- readLines(file)
  stock_data <- list()
  
  for (symbol in symbols) {
    data <- getSymbols(
      symbol,
      src = "yahoo",
      from = "2025-01-01",
      to = "2026-01-01",
      auto.assign = FALSE
    )
    
    stock_data[[symbol]] <- data.frame(
      Date = as.Date(index(data)),
      coredata(data)
    )
  }
  
  return(stock_data)
}

# Load portfolio data
portfolio_data <- load_stock_data()

# Display first six rows of Apple stock data
head(portfolio_data[["AAPL"]])
head(portfolio_data[["AAPL"]])

# Function to calculate basic statistics
calculate_statistics <- function(data) {
  prices <- data[[grep("\\.Close$", names(data))]]
  prices <- round(prices[!is.na(prices)], 2)
  
  frequencies <- table(prices)
  modes <- if (max(frequencies) == 1) {
    "No mode"
  } else {
    paste(names(frequencies)[frequencies ==
                               max(frequencies)], collapse = ", ")
  }
  
  data.frame(
    Mean = mean(prices),
    Mode = modes,
    Median = median(prices),
    Standard_Deviation = sd(prices),
    Moving_Average_20 = tail(SMA(prices, n = 20), 1)
  )
}

# Calculate statistics for all five stocks
statistics <- do.call(rbind, lapply(
  names(portfolio_data), function(symbol) {
    data.frame(
      Symbol = symbol,
      calculate_statistics(portfolio_data[[symbol]])
    )
  }
))

# Display statistics
print(statistics)