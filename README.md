# Harshkumar Patel — BDA400 Assignment 6

## Technical Analysis using R: Visualization Phase

This project is an interactive R Shiny dashboard that retrieves historical stock prices from Yahoo Finance and displays technical analysis charts and example trading signals.

## Features

- Yahoo Finance data retrieval using `quantmod`
- Daily, weekly and monthly time frames
- Line, candlestick and area price charts
- SMA 20 and SMA 50 overlays with independent on/off controls
- RSI (14) chart with 30 and 70 reference levels
- MACD (12, 26, 9) chart with MACD line, signal line and histogram
- Buy/Sell annotations when the 20-period SMA crosses the 50-period SMA
- Hold label for observations without a new crossover
- Latest signal table and recent data preview

## Files

- `app.R` — complete Shiny dashboard code
- `README.md` — project description and run instructions
- `Harshkumar_Patel_BDA400_Assignment6_Cover.docx` — submission cover page

## Requirements and setup

Open the project folder in RStudio or Posit Cloud. In the R console, install the required packages:

```r
install.packages(c(
  "shiny", "ggplot2", "quantmod", "TTR",
  "dplyr", "tidyr", "lubridate"
))
```

Then run:

```r
shiny::runApp()
```

The application downloads data from Yahoo Finance, so an internet connection is required. Enter a valid ticker symbol such as `AAPL`, `MSFT`, or `GOOGL`, choose a date range and click **Load / Refresh Stock Data**.

## Trading rule

- **Buy:** SMA 20 crosses above SMA 50.
- **Sell:** SMA 20 crosses below SMA 50.
- **Hold:** no new crossover occurs on that observation.

The app labels every observation as Buy, Sell or Hold, but only displays chart annotations for actual Buy and Sell crossover events to keep the visualization readable.

## Technical note

RSI and MACD use scales that differ from stock prices. They are therefore displayed in separate panels rather than being placed on the same price axis. The moving averages are overlaid directly on the stock price chart.

## Data and limitations

Historical prices are obtained from Yahoo Finance through the `quantmod` package. Availability and download success depend on the external data service and internet connection. The dashboard is an educational demonstration. Its signals are simplified historical rules, do not account for transaction costs or slippage, and should not be treated as investment advice.

## Student submission details

**Student:** Harshkumar Patel  
**Course:** BDA400 — Data Science Tools and Techniques  
**Assignment:** Assignment 6 — Technical Analysis using R (Visualization Phase)  
**GitHub repository:** Add your public GitHub repository URL here before submitting.
