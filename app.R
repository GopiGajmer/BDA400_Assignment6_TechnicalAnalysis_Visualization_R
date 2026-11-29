# ==============================================================================
# BDA400: Data Science Tools and Techniques
# Assignment 6: Technical Analysis using R, Visualization Phase
# Student Name: Gopi Sharan Gajmer Sunar
# ==============================================================================

# ------------------------------------------------------------------------------
# SECTION 1: DATA COLLECTION AND SETUP
# ------------------------------------------------------------------------------
# Note: Install required packages once if not already installed:
# install.packages(c("shiny", "ggplot2", "quantmod"))

library(shiny)
library(ggplot2)
library(quantmod)

# Helper function to safely fetch historical stock data from Yahoo Finance
# with error handling for invalid ticker symbols, network issues, or date ranges
fetch_stock_data <- function(symbol, start_date, end_date) {
  tryCatch({
    raw_data <- getSymbols(
      Symbols = trimws(toupper(symbol)),
      src = "yahoo",
      from = start_date,
      to = end_date,
      auto.assign = FALSE
    )
    if (is.null(raw_data) || nrow(raw_data) == 0) {
      return(NULL)
    }
    # Remove any rows containing NA values to prevent plotting issues
    raw_data <- na.omit(raw_data)
    return(raw_data)
  }, error = function(e) {
    return(NULL)
  })
}

# Helper function to compute Exponential Moving Average (EMA)
calc_ema <- function(prices, period) {
  n <- length(prices)
  if (n == 0) return(numeric(0))
  multiplier <- 2 / (period + 1)
  ema_vals <- numeric(n)
  ema_vals[1] <- prices[1]
  if (n >= 2) {
    for (i in 2:n) {
      ema_vals[i] <- (prices[i] - ema_vals[i - 1]) * multiplier + ema_vals[i - 1]
    }
  }
  return(ema_vals)
}

# Helper function to compute Relative Strength Index (RSI)
calc_rsi <- function(prices, period = 14) {
  n <- length(prices)
  rsi_vals <- rep(NA, n)
  if (n <= period) return(rsi_vals)
  
  diffs <- diff(prices)
  gains <- ifelse(diffs > 0, diffs, 0)
  losses <- ifelse(diffs < 0, abs(diffs), 0)
  
  avg_gain <- mean(gains[1:period])
  avg_loss <- mean(losses[1:period])
  
  rsi_vals[period + 1] <- ifelse(avg_loss == 0, 100, 100 - (100 / (1 + (avg_gain / avg_loss))))
  
  if ((period + 2) <= n) {
    for (i in (period + 2):n) {
      avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
      avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
      rsi_vals[i] <- ifelse(avg_loss == 0, 100, 100 - (100 / (1 + (avg_gain / avg_loss))))
    }
  }
  return(rsi_vals)
}

# ------------------------------------------------------------------------------
# SECTION 2: SHINY USER INTERFACE (UI) & INTERACTIVE WIDGETS
# ------------------------------------------------------------------------------
ui <- fluidPage(
  titlePanel("BDA400 Portfolio Visualization & Technical Analysis Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("1. Data Source & Symbol"),
      selectInput(
        inputId = "stock_symbol",
        label = "Select Portfolio Stock Symbol:",
        choices = c(
          "Apple Inc. (AAPL)" = "AAPL",
          "Microsoft Corp. (MSFT)" = "MSFT",
          "Alphabet Inc. (GOOGL)" = "GOOGL",
          "Amazon.com Inc. (AMZN)" = "AMZN",
          "NVIDIA Corp. (NVDA)" = "NVDA",
          "Tesla Inc. (TSLA)" = "TSLA"
        ),
        selected = "AAPL"
      ),
      textInput(
        inputId = "custom_symbol",
        label = "Or Enter Custom Ticker (Optional):",
        value = "",
        placeholder = "e.g., META, SPY"
      ),
      dateRangeInput(
        inputId = "date_range",
        label = "Select Date Range:",
        start = "2023-01-01",
        end = "2024-01-01"
      ),
      selectInput(
        inputId = "time_frame",
        label = "Select Time Frame:",
        choices = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),
      
      hr(),
      h4("2. Chart Type"),
      selectInput(
        inputId = "chart_type",
        label = "Select Chart Type:",
        choices = c("Line Graph", "Area Chart", "Candlestick"),
        selected = "Candlestick"
      ),
      
      hr(),
      h4("3. Technical Indicator Overlays"),
      checkboxGroupInput(
        inputId = "technical_indicators",
        label = "Toggle Indicators On/Off:",
        choices = c(
          "Moving Averages (SMA 20 & SMA 50)" = "Moving Averages",
          "Relative Strength Index (RSI 14)" = "RSI",
          "MACD (12, 26, 9)" = "MACD"
        ),
        selected = c("Moving Averages")
      ),
      
      hr(),
      h4("4. Trading Strategy & Annotations"),
      sliderInput(
        inputId = "short_ma_period",
        label = "Short MA Period (Buy/Sell Rule):",
        min = 5, max = 30, value = 20
      ),
      sliderInput(
        inputId = "long_ma_period",
        label = "Long MA Period (Buy/Sell Rule):",
        min = 20, max = 100, value = 50
      ),
      checkboxInput(
        inputId = "show_annotations",
        label = "Show Buy / Sell Signal Annotations",
        value = TRUE
      )
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel(
          "Price Chart & Signals",
          br(),
          plotOutput("stock_chart", height = "460px"),
          conditionalPanel(
            condition = "input.technical_indicators.indexOf('RSI') > -1",
            br(),
            plotOutput("rsi_chart", height = "220px")
          ),
          conditionalPanel(
            condition = "input.technical_indicators.indexOf('MACD') > -1",
            br(),
            plotOutput("macd_chart", height = "220px")
          )
        ),
        tabPanel(
          "Trading Signals Summary",
          br(),
          h4("Generated Trading Signals (Recent Observations)"),
          p("Signals are generated using Moving Average Crossover logic: Buy when Short MA crosses above Long MA, Sell when Short MA crosses below Long MA, and Hold otherwise."),
          verbatimTextOutput("signal_summary"),
          tableOutput("signals_table")
        )
      )
    )
  )
)

# ------------------------------------------------------------------------------
# SECTION 3 & 4: SERVER LOGIC, INDICATORS, TRADING RULES & ANNOTATIONS
# ------------------------------------------------------------------------------
server <- function(input, output) {
  
  # Reactive data fetcher with time-frame aggregation
  processed_data <- reactive({
    req(input$date_range)
    
    # Use custom symbol if entered; otherwise use dropdown selection
    active_symbol <- if (nzchar(trimws(input$custom_symbol))) {
      trimws(toupper(input$custom_symbol))
    } else {
      input$stock_symbol
    }
    
    # Fetch slightly earlier history so rolling indicators warm up cleanly
    buffer_start <- as.Date(input$date_range[1]) - 120
    stock_xts <- fetch_stock_data(active_symbol, buffer_start, input$date_range[2])
    
    validate(
      need(!is.null(stock_xts), paste("Unable to fetch data for symbol:", active_symbol, "- Please check the ticker and date range."))
    )
    
    # Convert to requested time frame (Daily, Weekly, Monthly)
    if (input$time_frame == "Weekly") {
      stock_xts <- to.weekly(stock_xts, indexAt = "lastof", drop.time = TRUE)
    } else if (input$time_frame == "Monthly") {
      stock_xts <- to.monthly(stock_xts, indexAt = "lastof", drop.time = TRUE)
    }
    
    # Build clean data frame from xts object
    df <- data.frame(
      Date = as.Date(index(stock_xts)),
      Open = as.numeric(Op(stock_xts)),
      High = as.numeric(Hi(stock_xts)),
      Low = as.numeric(Lo(stock_xts)),
      Close = as.numeric(Cl(stock_xts)),
      Volume = as.numeric(Vo(stock_xts))
    )
    
    # Compute Moving Averages (using user-selected short and long periods)
    short_n <- input$short_ma_period
    long_n <- input$long_ma_period
    
    df$Short_MA <- as.numeric(SMA(df$Close, n = min(short_n, max(1, nrow(df) - 1))))
    df$Long_MA  <- as.numeric(SMA(df$Close, n = min(long_n, max(1, nrow(df) - 1))))
    
    # Compute RSI (14-period)
    df$RSI <- calc_rsi(df$Close, period = 14)
    
    # Compute MACD (12, 26, 9)
    ema12 <- calc_ema(df$Close, 12)
    ema26 <- calc_ema(df$Close, 26)
    df$MACD_Line   <- ema12 - ema26
    df$Signal_Line <- calc_ema(df$MACD_Line, 9)
    df$MACD_Hist   <- df$MACD_Line - df$Signal_Line
    
    # --------------------------------------------------------------------------
    # SECTION 4: TRADING RULES & SIGNAL GENERATION
    # --------------------------------------------------------------------------
    # Buy when Short MA crosses above Long MA; Sell when Short MA crosses below Long MA; Hold otherwise
    n_rows <- nrow(df)
    df$Signal <- "Hold"
    df$Action_Signal <- NA_character_
    
    if (n_rows >= 2) {
      for (i in 2:n_rows) {
        if (!is.na(df$Short_MA[i]) && !is.na(df$Long_MA[i]) &&
            !is.na(df$Short_MA[i - 1]) && !is.na(df$Long_MA[i - 1])) {
          if (df$Short_MA[i] > df$Long_MA[i] && df$Short_MA[i - 1] <= df$Long_MA[i - 1]) {
            df$Signal[i] <- "Buy"
            df$Action_Signal[i] <- "Buy"
          } else if (df$Short_MA[i] < df$Long_MA[i] && df$Short_MA[i - 1] >= df$Long_MA[i - 1]) {
            df$Signal[i] <- "Sell"
            df$Action_Signal[i] <- "Sell"
          } else {
            df$Signal[i] <- "Hold"
          }
        }
      }
    }
    
    # Filter to exact user-selected date range
    filtered_df <- subset(df, Date >= as.Date(input$date_range[1]) & Date <= as.Date(input$date_range[2]))
    validate(
      need(nrow(filtered_df) > 0, "No trading days found in the selected date range.")
    )
    
    filtered_df$Symbol <- active_symbol
    return(filtered_df)
  })
  
  # Main Price Chart Output (Line, Area, or Candlestick + MA Overlays + Signal Annotations)
  output$stock_chart <- renderPlot({
    df <- processed_data()
    sym <- unique(df$Symbol)[1]
    
    p <- ggplot(df, aes(x = Date))
    
    # Apply selected chart type
    if (input$chart_type == "Line Graph") {
      p <- p + geom_line(aes(y = Close, color = "Close Price"), linewidth = 1)
    } else if (input$chart_type == "Area Chart") {
      p <- p +
        geom_area(aes(y = Close), fill = "#2b8cbe", alpha = 0.25) +
        geom_line(aes(y = Close, color = "Close Price"), linewidth = 1)
    } else if (input$chart_type == "Candlestick") {
      df$Direction <- ifelse(df$Close >= df$Open, "Bullish", "Bearish")
      bar_width <- if (input$time_frame == "Daily") 0.6 else if (input$time_frame == "Weekly") 4 else 15
      p <- ggplot(df, aes(x = Date)) +
        geom_segment(aes(xend = Date, y = Low, yend = High), color = "#444444", linewidth = 0.5) +
        geom_rect(
          aes(
            xmin = Date - bar_width / 2,
            xmax = Date + bar_width / 2,
            ymin = pmin(Open, Close),
            ymax = pmax(Open, Close),
            fill = Direction
          ),
          color = "#222222",
          linewidth = 0.2
        ) +
        scale_fill_manual(values = c("Bullish" = "#2ca25f", "Bearish" = "#de2d26"))
    }
    
    # Overlay Moving Averages if toggled ON
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p +
        geom_line(aes(y = Short_MA, color = "Short MA"), linewidth = 0.9, na.rm = TRUE) +
        geom_line(aes(y = Long_MA, color = "Long MA"), linewidth = 0.9, linetype = "dashed", na.rm = TRUE)
    }
    
    # Annotate Buy / Sell signals on the chart
    if (isTRUE(input$show_annotations)) {
      signal_points <- subset(df, !is.na(Action_Signal))
      if (nrow(signal_points) > 0) {
        p <- p +
          geom_point(
            data = signal_points,
            aes(x = Date, y = Close, shape = Action_Signal),
            size = 3.5,
            color = "#08519c"
          ) +
          geom_text(
            data = signal_points,
            aes(x = Date, y = Close, label = Action_Signal),
            vjust = -1.1,
            fontface = "bold",
            size = 3.8,
            color = "#08519c"
          )
      }
    }
    
    p <- p +
      scale_color_manual(
        name = "Series",
        values = c(
          "Close Price" = "#1f78b4",
          "Short MA"    = "#ff7f00",
          "Long MA"     = "#6a3d9a"
        )
      ) +
      labs(
        title = paste0(sym, " Stock Price (", input$time_frame, " - ", input$chart_type, ")"),
        subtitle = paste0("Trading Strategy: MA(", input$short_ma_period, ") / MA(", input$long_ma_period, ") Crossover Signals"),
        x = "Date",
        y = "Price (USD)"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "bottom"
      )
    
    print(p)
  })
  
  # RSI Subplot Output (shown when RSI overlay is toggled ON)
  output$rsi_chart <- renderPlot({
    req("RSI" %in% input$technical_indicators)
    df <- processed_data()
    
    ggplot(df, aes(x = Date, y = RSI)) +
      geom_line(color = "#756bb1", linewidth = 0.9, na.rm = TRUE) +
      geom_hline(yintercept = 70, linetype = "dashed", color = "#de2d26") +
      geom_hline(yintercept = 30, linetype = "dashed", color = "#2ca25f") +
      ylim(0, 100) +
      labs(
        title = "Relative Strength Index (RSI - 14 Period)",
        subtitle = "Overbought Threshold = 70 | Oversold Threshold = 30",
        x = "Date",
        y = "RSI"
      ) +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(face = "bold"))
  })
  
  # MACD Subplot Output (shown when MACD overlay is toggled ON)
  output$macd_chart <- renderPlot({
    req("MACD" %in% input$technical_indicators)
    df <- processed_data()
    
    ggplot(df, aes(x = Date)) +
      geom_col(aes(y = MACD_Hist), fill = "#bdbdbd", alpha = 0.7, na.rm = TRUE) +
      geom_line(aes(y = MACD_Line, color = "MACD Line"), linewidth = 0.9, na.rm = TRUE) +
      geom_line(aes(y = Signal_Line, color = "Signal Line"), linewidth = 0.9, linetype = "dashed", na.rm = TRUE) +
      scale_color_manual(
        name = "MACD",
        values = c("MACD Line" = "#1f78b4", "Signal Line" = "#e31a1c")
      ) +
      labs(
        title = "Moving Average Convergence Divergence (MACD 12, 26, 9)",
        x = "Date",
        y = "MACD"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "bottom"
      )
  })
  
  # Signal Summary Text Output
  output$signal_summary <- renderText({
    df <- processed_data()
    buy_cnt  <- sum(df$Signal == "Buy", na.rm = TRUE)
    sell_cnt <- sum(df$Signal == "Sell", na.rm = TRUE)
    hold_cnt <- sum(df$Signal == "Hold", na.rm = TRUE)
    latest_sig <- tail(df$Signal, 1)
    latest_close <- round(tail(df$Close, 1), 2)
    
    paste0(
      "Symbol: ", unique(df$Symbol)[1],
      " | Total Observations: ", nrow(df),
      " | Buy Crossovers: ", buy_cnt,
      " | Sell Crossovers: ", sell_cnt,
      " | Hold Days: ", hold_cnt,
      " | Latest Close: $", latest_close,
      " | Latest Signal: ", latest_sig
    )
  })
  
  # Table of Recent Observations & Trading Signals
  output$signals_table <- renderTable({
    df <- processed_data()
    out <- tail(df[, c("Date", "Open", "High", "Low", "Close", "Short_MA", "Long_MA", "RSI", "Signal")], 15)
    out$Date <- as.character(out$Date)
    out
  }, digits = 2)
}

# Launch the Shiny Application
shinyApp(ui = ui, server = server)
