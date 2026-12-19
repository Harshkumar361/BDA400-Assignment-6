# Harshkumar Patel
# BDA400 - Data Science Tools and Techniques
# Assignment 6: Technical Analysis using R (Visualization Phase)
#
# Run this application in RStudio / Posit Cloud:
#   install.packages(c("shiny", "ggplot2", "quantmod", "TTR", "dplyr", "tidyr", "lubridate"))
#   shiny::runApp()
#
# Data source: Yahoo Finance through quantmod.
# This dashboard is for educational analysis only, not investment advice.

required_packages <- c("shiny", "ggplot2", "quantmod", "TTR", "dplyr", "tidyr", "lubridate")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)
library(dplyr)
library(tidyr)
library(lubridate)

# -------------------------------------------------------------------------
# STEP 1: DATA COLLECTION AND SETUP
# -------------------------------------------------------------------------

fetch_stock_data <- function(symbol, start_date, end_date, timeframe) {
  # Download historical OHLCV data from Yahoo Finance.
  raw_data <- tryCatch(
    getSymbols(
      Symbols = toupper(symbol),
      src = "yahoo",
      from = as.Date(start_date),
      to = as.Date(end_date) + 1,
      auto.assign = FALSE,
      warnings = FALSE
    ),
    error = function(e) {
      stop(paste("Unable to download data. Check the ticker symbol and dates.", e$message))
    }
  )

  # Convert to weekly or monthly OHLC data when selected.
  if (timeframe == "Weekly") {
    raw_data <- to.weekly(raw_data, indexAt = "lastof", OHLC = TRUE)
  } else if (timeframe == "Monthly") {
    raw_data <- to.monthly(raw_data, indexAt = "lastof", OHLC = TRUE)
  }

  # Convert the xts object to a regular data frame.
  out <- data.frame(
    Date = as.Date(index(raw_data)),
    Open = as.numeric(Op(raw_data)),
    High = as.numeric(Hi(raw_data)),
    Low = as.numeric(Lo(raw_data)),
    Close = as.numeric(Cl(raw_data)),
    Volume = as.numeric(Vo(raw_data))
  )

  out <- out %>% filter(is.finite(Close), is.finite(Open), is.finite(High), is.finite(Low))
  if (nrow(out) < 2) stop("Not enough stock observations were returned for this date range.")
  out
}

# -------------------------------------------------------------------------
# STEP 2: TECHNICAL INDICATORS AND TRADING RULES
# -------------------------------------------------------------------------

add_indicators_and_signals <- function(data) {
  # TTR calculates indicators from closing prices.
  data$SMA20 <- as.numeric(SMA(data$Close, n = 20))
  data$SMA50 <- as.numeric(SMA(data$Close, n = 50))
  data$RSI14 <- as.numeric(RSI(data$Close, n = 14))

  macd_values <- MACD(data$Close, nFast = 12, nSlow = 26, nSig = 9, maType = "EMA")
  data$MACD <- as.numeric(macd_values[, "macd"])
  data$MACD_Signal <- as.numeric(macd_values[, "signal"])
  data$MACD_Histogram <- data$MACD - data$MACD_Signal

  # A Buy occurs when SMA20 crosses from at/below SMA50 to above it.
  # A Sell occurs when SMA20 crosses from at/above SMA50 to below it.
  # All other observations are labelled Hold.
  previous_short <- dplyr::lag(data$SMA20)
  previous_long <- dplyr::lag(data$SMA50)

  buy_signal <- !is.na(data$SMA20) & !is.na(data$SMA50) &
    !is.na(previous_short) & !is.na(previous_long) &
    data$SMA20 > data$SMA50 & previous_short <= previous_long

  sell_signal <- !is.na(data$SMA20) & !is.na(data$SMA50) &
    !is.na(previous_short) & !is.na(previous_long) &
    data$SMA20 < data$SMA50 & previous_short >= previous_long

  data$Signal <- ifelse(buy_signal, "Buy",
                        ifelse(sell_signal, "Sell", "Hold"))
  data
}

# -------------------------------------------------------------------------
# STEP 3: USER INTERFACE
# -------------------------------------------------------------------------

ui <- fluidPage(
  titlePanel("Stock Portfolio Technical Analysis Dashboard"),
  sidebarLayout(
    sidebarPanel(
      textInput("symbol", "Stock ticker symbol:", value = "AAPL"),
      dateRangeInput(
        "date_range", "Select date range:",
        start = Sys.Date() - 365,
        end = Sys.Date(),
        min = "2000-01-01",
        max = Sys.Date()
      ),
      selectInput(
        "time_frame", "Time frame:",
        choices = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),
      selectInput(
        "chart_type", "Stock chart type:",
        choices = c("Line", "Candlestick", "Area"),
        selected = "Line"
      ),
      checkboxGroupInput(
        "indicators", "Show technical indicators:",
        choices = c("SMA 20", "SMA 50", "RSI", "MACD"),
        selected = c("SMA 20", "SMA 50", "RSI", "MACD")
      ),
      actionButton("refresh", "Load / Refresh Stock Data", class = "btn-primary"),
      helpText("Example tickers: AAPL, MSFT, GOOGL, AMZN, TSLA."),
      helpText("Yahoo Finance data requires an internet connection.")
    ),
    mainPanel(
      h4(textOutput("stock_heading")),
      verbatimTextOutput("status"),
      plotOutput("price_chart", height = "470px"),
      conditionalPanel(
        condition = "input.indicators.includes('RSI')",
        h4("Relative Strength Index (RSI - 14)"),
        plotOutput("rsi_chart", height = "220px")
      ),
      conditionalPanel(
        condition = "input.indicators.includes('MACD')",
        h4("Moving Average Convergence Divergence (MACD)"),
        plotOutput("macd_chart", height = "240px")
      ),
      h4("Latest trading signals"),
      tableOutput("signals_table"),
      h4("Data preview"),
      tableOutput("data_preview"),
      p("Educational project only. Signals are rule-based examples and are not financial recommendations.")
    )
  )
)

# -------------------------------------------------------------------------
# STEP 4: SERVER LOGIC, VISUALIZATION, FILTERING AND ANNOTATIONS
# -------------------------------------------------------------------------

server <- function(input, output, session) {

  stock_data <- eventReactive(input$refresh, {
    req(input$symbol, input$date_range)
    validate(
      need(input$date_range[1] < input$date_range[2],
           "Please select a date range with a start date before the end date.")
    )

    tryCatch({
      raw <- fetch_stock_data(
        symbol = input$symbol,
        start_date = input$date_range[1],
        end_date = input$date_range[2],
        timeframe = input$time_frame
      )
      add_indicators_and_signals(raw)
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = 8)
      NULL
    })
  }, ignoreInit = FALSE)

  output$stock_heading <- renderText({
    paste("Technical analysis for", toupper(input$symbol))
  })

  output$status <- renderText({
    data <- stock_data()
    if (is.null(data)) {
      "No data loaded. Check the ticker symbol, date range and internet connection."
    } else {
      paste("Observations:", nrow(data),
            "| Period:", format(min(data$Date)), "to", format(max(data$Date)))
    }
  })

  output$price_chart <- renderPlot({
    data <- stock_data()
    req(data)

    # Keep only the selected date range.
    data <- data %>%
      filter(Date >= as.Date(input$date_range[1]),
             Date <= as.Date(input$date_range[2]))

    validate(need(nrow(data) > 0, "No observations are available for this selection."))

    p <- ggplot(data, aes(x = Date))

    # Choose one of the three requested price chart types.
    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), linewidth = 0.7, color = "steelblue")
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = Close), fill = "skyblue", alpha = 0.45) +
        geom_line(aes(y = Close), color = "steelblue", linewidth = 0.5)
    } else {
      p <- p +
        geom_segment(aes(x = Date, xend = Date, y = Low, yend = High),
                     color = "grey35", linewidth = 0.45) +
        geom_rect(
          aes(
            xmin = Date - 0.35, xmax = Date + 0.35,
            ymin = pmin(Open, Close), ymax = pmax(Open, Close),
            fill = Close >= Open
          ),
          color = "grey25", linewidth = 0.25
        ) +
        scale_fill_manual(values = c("TRUE" = "seagreen3", "FALSE" = "tomato"),
                          guide = "none")
    }

    # Moving averages are plotted on the stock-price chart and can be toggled.
    if ("SMA 20" %in% input$indicators) {
      p <- p + geom_line(aes(y = SMA20, color = "SMA 20"), linewidth = 0.65, na.rm = TRUE)
    }
    if ("SMA 50" %in% input$indicators) {
      p <- p + geom_line(aes(y = SMA50, color = "SMA 50"), linewidth = 0.65, na.rm = TRUE)
    }

    # Mark only crossover events to keep the chart readable.
    event_data <- data %>% filter(Signal %in% c("Buy", "Sell"))
    if (nrow(event_data) > 0) {
      p <- p +
        geom_point(
          data = event_data,
          aes(y = Close, shape = Signal, color = Signal),
          size = 3.2, inherit.aes = TRUE
        ) +
        geom_text(
          data = event_data,
          aes(y = Close, label = Signal, color = Signal),
          vjust = ifelse(event_data$Signal == "Buy", 1.7, -0.8),
          size = 3, show.legend = FALSE
        )
    }

    p +
      scale_color_manual(
        values = c("SMA 20" = "orange", "SMA 50" = "purple",
                   "Buy" = "darkgreen", "Sell" = "red"),
        breaks = c("SMA 20", "SMA 50", "Buy", "Sell")
      ) +
      labs(
        title = paste(toupper(input$symbol), "-", input$chart_type, "Chart"),
        x = "Date", y = "Price (USD)", color = "Series",
        caption = "Source: Yahoo Finance | Buy/Sell markers indicate SMA crossover events"
      ) +
      theme_minimal() +
      theme(legend.position = "bottom")
  })

  output$rsi_chart <- renderPlot({
    req("RSI" %in% input$indicators)
    data <- stock_data()
    req(data)
    ggplot(data, aes(x = Date, y = RSI14)) +
      geom_line(color = "darkorange", linewidth = 0.65, na.rm = TRUE) +
      geom_hline(yintercept = c(30, 70), linetype = "dashed",
                 color = "firebrick", alpha = 0.75) +
      coord_cartesian(ylim = c(0, 100)) +
      labs(x = "Date", y = "RSI", title = "RSI (14-period)") +
      theme_minimal()
  })

  output$macd_chart <- renderPlot({
    req("MACD" %in% input$indicators)
    data <- stock_data()
    req(data)
    ggplot(data, aes(x = Date)) +
      geom_col(aes(y = MACD_Histogram), fill = "grey70", na.rm = TRUE) +
      geom_line(aes(y = MACD, color = "MACD"), linewidth = 0.65, na.rm = TRUE) +
      geom_line(aes(y = MACD_Signal, color = "Signal"), linewidth = 0.65, na.rm = TRUE) +
      scale_color_manual(values = c("MACD" = "steelblue", "Signal" = "firebrick")) +
      labs(x = "Date", y = "Value", color = "Line",
           title = "MACD (12, 26, 9)") +
      theme_minimal() +
      theme(legend.position = "bottom")
  })

  output$signals_table <- renderTable({
    data <- stock_data()
    req(data)
    data %>%
      filter(Signal != "Hold") %>%
      arrange(desc(Date)) %>%
      select(Date, Close, SMA20, SMA50, Signal) %>%
      head(10) %>%
      mutate(across(where(is.numeric), ~ round(.x, 2)))
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$data_preview <- renderTable({
    data <- stock_data()
    req(data)
    data %>%
      arrange(desc(Date)) %>%
      select(Date, Open, High, Low, Close, Volume, SMA20, SMA50, RSI14, Signal) %>%
      head(8) %>%
      mutate(across(where(is.numeric), ~ round(.x, 2)))
  }, striped = TRUE, bordered = TRUE, spacing = "s")
}

# -------------------------------------------------------------------------
# STEP 5: RUN THE SHINY APPLICATION
# -------------------------------------------------------------------------

shinyApp(ui = ui, server = server)
