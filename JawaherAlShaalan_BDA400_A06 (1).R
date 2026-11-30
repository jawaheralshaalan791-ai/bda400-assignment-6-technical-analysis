# ==============================================================================
# BDA400 - Assignment 6: Technical Analysis using R (Visualization Phase)
# Student: Jawaher Al Shaalan
# ==============================================================================

# ==============================================================================
# Step 1: Data Collection and Setup
# ==============================================================================
library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)

stock_symbol <- "AAPL"
start_date   <- "2023-01-01"
end_date     <- "2023-07-01"

fetch_stock_data <- function(symbol, from_date, to_date) {
  tryCatch(
    {
      data_xts <- getSymbols(
        Symbols     = symbol,
        src         = "yahoo",
        from        = from_date,
        to          = to_date,
        auto.assign = FALSE
      )
      
      if (is.null(data_xts) || nrow(data_xts) == 0) {
        stop("No stock data returned.")
      }
      
      na.omit(data_xts)
    },
    error = function(e) {
      message("Error fetching data: ", e$message)
      NULL
    }
  )
}

stock_data <- fetch_stock_data(stock_symbol, start_date, end_date)

# ==============================================================================
# Step 2: Visualizing Stock Data (Shiny UI)
# ==============================================================================
ui <- fluidPage(
  titlePanel("Portfolio Technical Analysis Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      textInput("stock_symbol", "Stock Ticker Symbol:", value = stock_symbol),
      dateRangeInput(
        "date_range",
        "Select Date Range:",
        start = start_date,
        end   = end_date
      ),
      selectInput(
        "time_frame",
        "Select Time Frame:",
        choices  = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),
      selectInput(
        "chart_type",
        "Select Chart Type:",
        choices  = c("Line", "Area", "Candlestick"),
        selected = "Line"
      ),
      checkboxGroupInput(
        "technical_indicators",
        "Overlay Technical Indicators:",
        choices = c("Moving Averages", "RSI", "MACD")
      )
    ),
    
    mainPanel(
      plotOutput("stock_chart", height = "450px"),
      conditionalPanel(
        condition = "input.technical_indicators && input.technical_indicators.includes('RSI')",
        plotOutput("rsi_plot", height = "220px")
      ),
      conditionalPanel(
        condition = "input.technical_indicators && input.technical_indicators.includes('MACD')",
        plotOutput("macd_plot", height = "220px")
      )
    )
  )
)

# ==============================================================================
# Step 3 & Step 4: Server Logic, Technical Indicators & Trading Rule Annotations
# ==============================================================================
server <- function(input, output) {
  
  filtered_stock_df <- reactive({
    req(input$stock_symbol, input$date_range)
    
    symbol_clean <- toupper(trimws(input$stock_symbol))
    raw_xts <- fetch_stock_data(
      symbol    = symbol_clean,
      from_date = input$date_range[1],
      to_date   = input$date_range[2]
    )
    
    validate(
      need(!is.null(raw_xts) && nrow(raw_xts) > 0, "No stock data available for this selection.")
    )
    
    tf_xts <- switch(
      input$time_frame,
      "Daily"   = raw_xts,
      "Weekly"  = to.weekly(raw_xts, indexAt = "lastof", drop.time = TRUE, name = symbol_clean),
      "Monthly" = to.monthly(raw_xts, indexAt = "lastof", drop.time = TRUE, name = symbol_clean)
    )
    
    df <- data.frame(
      Date   = as.Date(index(tf_xts)),
      Open   = as.numeric(Op(tf_xts)),
      High   = as.numeric(Hi(tf_xts)),
      Low    = as.numeric(Lo(tf_xts)),
      Close  = as.numeric(Cl(tf_xts)),
      Volume = as.numeric(Vo(tf_xts)),
      stringsAsFactors = FALSE
    )
    
    df <- na.omit(df)
    df$Direction <- ifelse(df$Close >= df$Open, "Up", "Down")
    df$xmin      <- df$Date - 0.35
    df$xmax      <- df$Date + 0.35
    df$ymin      <- pmin(df$Open, df$Close)
    df$ymax      <- pmax(df$Open, df$Close)
    
    # Step 3: Technical Indicators (Moving Averages, RSI, MACD)
    df$SMA20 <- as.numeric(TTR::SMA(df$Close, n = 20))
    df$SMA50 <- as.numeric(TTR::SMA(df$Close, n = 50))
    
    df$RSI <- tryCatch(
      as.numeric(TTR::RSI(df$Close, n = 14)),
      error = function(e) rep(NA_real_, nrow(df))
    )
    
    macd_res <- tryCatch(
      TTR::MACD(df$Close, nFast = 12, nSlow = 26, nSig = 9, maType = "EMA"),
      error = function(e) NULL
    )
    
    if (!is.null(macd_res)) {
      df$MACD        <- as.numeric(macd_res[, "macd"])
      df$MACD_Signal <- as.numeric(macd_res[, "signal"])
      df$MACD_Hist   <- df$MACD - df$MACD_Signal
    } else {
      df$MACD        <- rep(NA_real_, nrow(df))
      df$MACD_Signal <- rep(NA_real_, nrow(df))
      df$MACD_Hist   <- rep(NA_real_, nrow(df))
    }
    
    # Step 4: Trading Rules (20-period vs. 50-period SMA crossover)
    df$Signal <- ifelse(
      !is.na(df$SMA20) & !is.na(df$SMA50) & df$SMA20 > df$SMA50, "Buy",
      ifelse(
        !is.na(df$SMA20) & !is.na(df$SMA50) & df$SMA20 < df$SMA50, "Sell",
        "Hold"
      )
    )
    
    return(df)
  })
  
  output$stock_chart <- renderPlot({
    df <- filtered_stock_df()
    
    p <- ggplot(df, aes(x = Date)) +
      labs(
        title    = paste(toupper(trimws(input$stock_symbol)), "-", input$time_frame, input$chart_type, "Chart"),
        subtitle = paste("Date Range:", min(df$Date), "to", max(df$Date)),
        x        = "Date",
        y        = "Price ($)"
      ) +
      theme_minimal(base_size = 13)
    
    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), color = "#1f77b4", linewidth = 1)
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(
        aes(y = Close),
        fill      = "#1f77b4",
        alpha     = 0.25,
        color     = "#1f77b4",
        linewidth = 0.8
      )
    } else if (input$chart_type == "Candlestick") {
      p <- p +
        geom_segment(
          aes(x = Date, xend = Date, y = Low, yend = High, color = Direction),
          linewidth = 0.6
        ) +
        geom_rect(
          aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = Direction),
          color     = "black",
          linewidth = 0.3
        ) +
        scale_fill_manual(values = c("Up" = "#4caf50", "Down" = "#ef5350")) +
        guides(fill = "none")
    }
    
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p +
        geom_line(aes(y = SMA20, color = "SMA (20)"), linewidth = 0.9, na.rm = TRUE) +
        geom_line(aes(y = SMA50, color = "SMA (50)"), linewidth = 0.9, na.rm = TRUE)
    }
    
    # Step 4: Annotate trading signals on the stock price chart
    signal_points <- df[df$Signal %in% c("Buy", "Sell"), ]
    if (nrow(signal_points) > 0) {
      p <- p + geom_text(
        data  = signal_points,
        aes(x = Date, y = Close, label = Signal),
        vjust = -0.8,
        size  = 3,
        color = "blue",
        na.rm = TRUE
      )
    }
    
    p <- p +
      scale_color_manual(
        name   = "Legend",
        values = c(
          "SMA (20)" = "#ff7f0e",
          "SMA (50)" = "#6a3d9a",
          "Up"       = "#2e7d32",
          "Down"     = "#c62828"
        )
      )
    
    print(p)
  })
  
  output$rsi_plot <- renderPlot({
    req("RSI" %in% input$technical_indicators)
    df <- filtered_stock_df()
    
    p_rsi <- ggplot(df, aes(x = Date, y = RSI)) +
      geom_line(color = "#008080", linewidth = 0.9, na.rm = TRUE) +
      geom_hline(yintercept = 70, linetype = "dashed", color = "#c62828") +
      geom_hline(yintercept = 30, linetype = "dashed", color = "#2e7d32") +
      coord_cartesian(ylim = c(0, 100)) +
      labs(
        title = "Relative Strength Index (RSI - 14)",
        x     = "Date",
        y     = "RSI"
      ) +
      theme_minimal(base_size = 12)
    
    print(p_rsi)
  })
  
  output$macd_plot <- renderPlot({
    req("MACD" %in% input$technical_indicators)
    df <- filtered_stock_df()
    
    p_macd <- ggplot(df, aes(x = Date)) +
      geom_hline(yintercept = 0, color = "gray60", linewidth = 0.6) +
      geom_col(aes(y = MACD_Hist), fill = "#90caf9", alpha = 0.7, na.rm = TRUE) +
      geom_line(aes(y = MACD, color = "MACD"), linewidth = 0.9, na.rm = TRUE) +
      geom_line(aes(y = MACD_Signal, color = "Signal"), linewidth = 0.9, na.rm = TRUE) +
      scale_color_manual(
        name   = "MACD",
        values = c("MACD" = "#0d47a1", "Signal" = "#e65100")
      ) +
      labs(
        title = "MACD (12, 26, 9)",
        x     = "Date",
        y     = "Value"
      ) +
      theme_minimal(base_size = 12)
    
    print(p_macd)
  })
}

shinyApp(ui = ui, server = server)