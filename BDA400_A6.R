# BDA400 Assignment 6 - R Shiny Portfolio Dashboard
# Step 1: Load packages
library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)

# Step 2: UI
ui <- fluidPage(
  titlePanel("BDA400 Portfolio Dashboard (R Shiny)"),
  sidebarLayout(
    sidebarPanel(
      textInput("stock_symbol", "Stock Symbol:", value = "AAPL"),
      dateRangeInput("date_range", "Select Date Range:",
                     start = "2023-01-01", end = "2023-07-01"),
      selectInput("time_frame", "Select Time Frame:",
                  choices = c("Daily", "Weekly", "Monthly"),
                  selected = "Daily"),
      selectInput("chart_type", "Chart Type:",
                  choices = c("Line", "Area"),
                  selected = "Line"),
      checkboxGroupInput(
        "technical_indicators",
        "Overlay Technical Indicators:",
        choices = c("Moving Averages", "RSI", "MACD"),
        selected = c("Moving Averages")
      ),
      checkboxInput("show_signals", "Show Buy/Sell/Hold Signals", value = TRUE)
    ),
    mainPanel(
      plotOutput("stock_chart", height = "520px")
    )
  )
)

# Step 3: Server
server <- function(input, output) {
  
  stock_raw <- reactive({
    req(input$stock_symbol, input$date_range)
    tryCatch({
      getSymbols(
        Symbols = toupper(trimws(input$stock_symbol)),
        src = "yahoo",
        from = input$date_range[1],
        to = input$date_range[2],
        auto.assign = FALSE
      )
    }, error = function(e) NULL)
  })
  
  output$stock_chart <- renderPlot({
    xts_data <- stock_raw()
    validate(need(!is.null(xts_data), "Stock data load bhayena. Symbol wa date range check garnuhos."))
    
    # Time frame conversion
    if (input$time_frame == "Weekly") {
      xts_data <- to.weekly(xts_data, OHLC = TRUE)
    } else if (input$time_frame == "Monthly") {
      xts_data <- to.monthly(xts_data, OHLC = TRUE)
    }
    
    close_price <- as.numeric(Cl(xts_data))
    dates <- index(xts_data)
    
    # Technical indicators
    sma_20 <- SMA(close_price, n = 20)
    sma_50 <- SMA(close_price, n = 50)
    rsi_14 <- RSI(close_price, n = 14)
    macd_df <- MACD(close_price, nFast = 12, nSlow = 26, nSig = 9)
    
    # Trading signals (crossover rule)
    signal <- ifelse(
      !is.na(sma_20) & !is.na(sma_50) & sma_20 > sma_50, "Buy",
      ifelse(!is.na(sma_20) & !is.na(sma_50) & sma_20 < sma_50, "Sell", "Hold")
    )
    
    df <- data.frame(
      Date = dates,
      Close = close_price,
      SMA20 = sma_20,
      SMA50 = sma_50,
      RSI = rsi_14,
      MACD = macd_df[, "macd"],
      Signal = signal
    )
    
    p <- ggplot(df, aes(x = Date, y = Close))
    
    if (input$chart_type == "Area") {
      p <- p + geom_area(fill = "lightblue", alpha = 0.4) +
        geom_line(color = "steelblue", linewidth = 0.8)
    } else {
      p <- p + geom_line(color = "steelblue", linewidth = 0.9)
    }
    
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p +
        geom_line(aes(y = SMA20, color = "SMA 20"), na.rm = TRUE) +
        geom_line(aes(y = SMA50, color = "SMA 50"), na.rm = TRUE)
    }
    
    if (isTRUE(input$show_signals)) {
      sig_pts <- subset(df, Signal %in% c("Buy", "Sell"))
      if (nrow(sig_pts) > 0) {
        p <- p + geom_text(
          data = sig_pts,
          aes(label = Signal),
          vjust = -0.8,
          size = 3,
          color = "darkblue",
          check_overlap = TRUE
        )
      }
    }
    
    p <- p +
      labs(
        title = paste(toupper(input$stock_symbol), "Stock Price & Indicators"),
        x = "Date",
        y = "Price",
        color = "Indicators"
      ) +
      theme_minimal()
    
    print(p)
  })
}

shinyApp(ui = ui, server = server)