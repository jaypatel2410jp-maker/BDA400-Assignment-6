# BDA400 Assignment 6
# Interactive stock portfolio visualization dashboard
#
# This app downloads stock data from Yahoo Finance, displays price charts,
# calculates technical indicators, and marks moving-average crossover signals.
#
# Educational example only. Signals are not investment advice.

# ---- 1. Install and load packages ----

required_packages <- c("shiny", "ggplot2", "quantmod", "TTR", "dplyr")

packages_to_install <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(packages_to_install) > 0) {
  install.packages(packages_to_install)
}

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)
library(dplyr)


# ---- 2. Define the user interface (UI) ----

ui <- fluidPage(
  titlePanel("Stock Portfolio Visualization Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      textInput(
        inputId = "ticker",
        label = "Stock ticker:",
        value = "AAPL"
      ),
      
      dateRangeInput(
        inputId = "date_range",
        label = "Select date range:",
        start = Sys.Date() - 365,
        end = Sys.Date(),
        min = as.Date("1990-01-01"),
        max = Sys.Date()
      ),
      
      selectInput(
        inputId = "time_frame",
        label = "Display frequency:",
        choices = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),
      
      selectInput(
        inputId = "chart_type",
        label = "Price chart type:",
        choices = c("Line", "Area", "Candlestick"),
        selected = "Line"
      ),
      
      checkboxGroupInput(
        inputId = "technical_indicators",
        label = "Show indicators:",
        choices = c("Moving Averages", "RSI", "MACD"),
        selected = c("Moving Averages", "RSI", "MACD")
      ),
      
      numericInput(
        inputId = "short_ma",
        label = "Short moving average (periods):",
        value = 20,
        min = 2,
        max = 200
      ),
      
      numericInput(
        inputId = "long_ma",
        label = "Long moving average (periods):",
        value = 50,
        min = 3,
        max = 300
      ),
      
      helpText(
        "Buy and Sell labels mark crossover events. ",
        "Other periods are labelled Hold."
      )
    ),
    
    mainPanel(
      h3("Stock price and moving averages"),
      plotOutput("price_chart", height = "500px"),
      
      h3("RSI"),
      plotOutput("rsi_chart", height = "250px"),
      
      h3("MACD"),
      plotOutput("macd_chart", height = "250px"),
      
      h3("Recent crossover signals"),
      tableOutput("signals_table")
    )
  )
)


# ---- 3. Define the server logic ----

server <- function(input, output, session) {
  
  # Download stock data and calculate indicators.
  #
  # We download extra history before the selected start date so that
  # moving averages and indicators have earlier observations to use.
  # The chart itself will still show only the dates selected by the user.
  calculated_data <- reactive({
    
    req(input$ticker)
    req(input$date_range)
    req(input$short_ma)
    req(input$long_ma)
    
    validate(
      need(
        input$short_ma < input$long_ma,
        "The short moving-average period must be smaller than the long period."
      )
    )
    
    selected_start <- as.Date(input$date_range[1])
    selected_end <- as.Date(input$date_range[2])
    
    fetch_start <- selected_start - 2200
    fetch_end <- selected_end + 1
    
    raw_data <- tryCatch(
      quantmod::getSymbols(
        Symbols = toupper(trimws(input$ticker)),
        src = "yahoo",
        from = fetch_start,
        to = fetch_end,
        auto.assign = FALSE
      ),
      error = function(error) NULL
    )
    
    validate(
      need(
        !is.null(raw_data) && NROW(raw_data) > 0,
        paste(
          "No stock data was returned.",
          "Check the ticker, dates, and internet connection."
        )
      )
    )
    
    # Convert the downloaded OHLC time series into a regular data frame.
    stock_df <- data.frame(
      Date = as.Date(zoo::index(raw_data)),
      Open = as.numeric(quantmod::Op(raw_data)),
      High = as.numeric(quantmod::Hi(raw_data)),
      Low = as.numeric(quantmod::Lo(raw_data)),
      Close = as.numeric(quantmod::Cl(raw_data))
    )
    
    stock_df <- stock_df[stats::complete.cases(stock_df), ]
    
    validate(
      need(
        nrow(stock_df) > 0,
        "There are no complete price observations for this selection."
      )
    )
    
    # Assign each observation to a daily, weekly, or monthly time bucket.
    if (input$time_frame == "Daily") {
      stock_df$Bucket <- stock_df$Date
    } else if (input$time_frame == "Weekly") {
      weekday_number <- as.POSIXlt(stock_df$Date)$wday
      days_since_monday <- (weekday_number + 6L) %% 7L
      stock_df$Bucket <- stock_df$Date - days_since_monday
    } else {
      stock_df$Bucket <- as.Date(
        paste0(format(stock_df$Date, "%Y-%m"), "-01")
      )
    }
    
    # Combine daily observations into OHLC bars for the selected frequency.
    stock_df <- stock_df |>
      dplyr::group_by(Bucket) |>
      dplyr::summarise(
        Date = max(Date),
        Open = dplyr::first(Open),
        High = max(High, na.rm = TRUE),
        Low = min(Low, na.rm = TRUE),
        Close = dplyr::last(Close),
        .groups = "drop"
      ) |>
      dplyr::arrange(Date)
    
    validate(
      need(
        nrow(stock_df) >= 2,
        "Not enough observations. Try a longer date range."
      )
    )
    
    # Calculate the two simple moving averages.
    stock_df$ShortMA <- as.numeric(
      TTR::SMA(stock_df$Close, n = input$short_ma)
    )
    
    stock_df$LongMA <- as.numeric(
      TTR::SMA(stock_df$Close, n = input$long_ma)
    )
    
    # Calculate RSI using the standard 14-period setting.
    stock_df$RSI <- as.numeric(
      TTR::RSI(stock_df$Close, n = 14)
    )
    
    # Calculate MACD and its signal line.
    macd_matrix <- as.matrix(
      TTR::MACD(
        stock_df$Close,
        nFast = 12,
        nSlow = 26,
        nSig = 9,
        percent = FALSE
      )
    )
    
    stock_df$MACD <- as.numeric(macd_matrix[, 1])
    stock_df$MACD_Signal <- as.numeric(macd_matrix[, 2])
    
    # A Buy event occurs when the short MA crosses from at/below
    # the long MA to above it. A Sell event is the reverse.
    previous_short_ma <- dplyr::lag(stock_df$ShortMA)
    previous_long_ma <- dplyr::lag(stock_df$LongMA)
    
    buy_cross <- (
      !is.na(stock_df$ShortMA) &
        !is.na(stock_df$LongMA) &
        !is.na(previous_short_ma) &
        !is.na(previous_long_ma) &
        previous_short_ma <= previous_long_ma &
        stock_df$ShortMA > stock_df$LongMA
    )
    
    sell_cross <- (
      !is.na(stock_df$ShortMA) &
        !is.na(stock_df$LongMA) &
        !is.na(previous_short_ma) &
        !is.na(previous_long_ma) &
        previous_short_ma >= previous_long_ma &
        stock_df$ShortMA < stock_df$LongMA
    )
    
    stock_df$Signal <- "Hold"
    stock_df$Signal[which(buy_cross)] <- "Buy"
    stock_df$Signal[which(sell_cross)] <- "Sell"
    
    stock_df
  })
  
  
  # Restrict the displayed observations to the date range selected in the UI.
  display_data <- reactive({
    req(input$date_range)
    
    all_data <- calculated_data()
    
    selected_start <- as.Date(input$date_range[1])
    selected_end <- as.Date(input$date_range[2])
    
    visible_data <- all_data |>
      dplyr::filter(Date >= selected_start, Date <= selected_end)
    
    validate(
      need(
        nrow(visible_data) > 0,
        "No observations fall within the selected date range."
      )
    )
    
    visible_data
  })
  
  
  # ---- 4. Draw the price chart and moving-average overlays ----
  
  output$price_chart <- renderPlot({
    df <- display_data()
    
    validate(
      need(
        nrow(df) > 0,
        "No data is available to plot."
      )
    )
    
    price_chart <- ggplot(df, aes(x = Date))
    
    if (input$chart_type == "Line") {
      price_chart <- price_chart +
        geom_line(aes(y = Close), color = "#2C7FB8", linewidth = 0.8)
    }
    
    if (input$chart_type == "Area") {
      price_chart <- price_chart +
        geom_area(
          aes(y = Close),
          fill = "#74A9CF",
          alpha = 0.55
        ) +
        geom_line(
          aes(y = Close),
          color = "#2C7FB8",
          linewidth = 0.6
        )
    }
    
    if (input$chart_type == "Candlestick") {
      candle_width <- switch(
        input$time_frame,
        Daily = 0.35,
        Weekly = 2.5,
        Monthly = 12
      )
      
      df$Direction <- ifelse(df$Close >= df$Open, "Up", "Down")
      
      price_chart <- ggplot(df, aes(x = Date)) +
        geom_linerange(
          aes(ymin = Low, ymax = High),
          color = "grey35",
          linewidth = 0.5
        ) +
        geom_rect(
          aes(
            xmin = Date - candle_width,
            xmax = Date + candle_width,
            ymin = pmin(Open, Close),
            ymax = pmax(Open, Close),
            fill = Direction
          ),
          color = "grey25",
          linewidth = 0.3
        ) +
        scale_fill_manual(
          values = c("Up" = "#2A9D8F", "Down" = "#D95F5F")
        ) +
        guides(fill = "none")
    }
    
    # Add the moving averages only when the user has selected them.
    if ("Moving Averages" %in% input$technical_indicators) {
      price_chart <- price_chart +
        geom_line(
          aes(y = ShortMA, color = "Short MA"),
          linewidth = 0.8,
          na.rm = TRUE
        ) +
        geom_line(
          aes(y = LongMA, color = "Long MA"),
          linewidth = 0.8,
          na.rm = TRUE
        ) +
        scale_color_manual(
          name = "Moving average",
          values = c(
            "Short MA" = "#E68613",
            "Long MA" = "#7B3294"
          )
        )
    }
    
    # Add text labels only for Buy and Sell crossover events.
    signal_rows <- df |>
      dplyr::filter(Signal %in% c("Buy", "Sell"))
    
    if (nrow(signal_rows) > 0) {
      price_chart <- price_chart +
        geom_text(
          data = signal_rows,
          aes(x = Date, y = Close, label = Signal),
          inherit.aes = FALSE,
          color = "blue",
          vjust = -0.8,
          size = 3.5
        )
    }
    
    price_chart +
      labs(
        title = paste(
          toupper(trimws(input$ticker)),
          "stock price"
        ),
        subtitle = paste(
          input$time_frame,
          "observations;",
          "Buy/Sell labels show moving-average crossover events"
        ),
        x = "Date",
        y = "Price (USD)"
      ) +
      theme_minimal()
  })
  
  
  # ---- 5. Draw RSI in its own panel ----
  
  output$rsi_chart <- renderPlot({
    validate(
      need(
        "RSI" %in% input$technical_indicators,
        "Select RSI in the indicator options to display it."
      )
    )
    
    df <- display_data()
    
    ggplot(df, aes(x = Date, y = RSI)) +
      geom_line(color = "#1B9E77", linewidth = 0.8, na.rm = TRUE) +
      geom_hline(
        yintercept = c(30, 70),
        linetype = "dashed",
        color = "grey45"
      ) +
      scale_y_continuous(limits = c(0, 100)) +
      labs(
        title = "Relative Strength Index (14 periods)",
        x = "Date",
        y = "RSI"
      ) +
      theme_minimal()
  })
  
  
  # ---- 6. Draw MACD in its own panel ----
  
  output$macd_chart <- renderPlot({
    validate(
      need(
        "MACD" %in% input$technical_indicators,
        "Select MACD in the indicator options to display it."
      )
    )
    
    df <- display_data()
    
    ggplot(df, aes(x = Date)) +
      geom_hline(yintercept = 0, color = "grey55") +
      geom_line(
        aes(y = MACD, color = "MACD"),
        linewidth = 0.8,
        na.rm = TRUE
      ) +
      geom_line(
        aes(y = MACD_Signal, color = "Signal line"),
        linewidth = 0.8,
        na.rm = TRUE
      ) +
      scale_color_manual(
        name = "Series",
        values = c(
          "MACD" = "#2C7FB8",
          "Signal line" = "#D95F5F"
        )
      ) +
      labs(
        title = "Moving Average Convergence Divergence",
        x = "Date",
        y = "MACD"
      ) +
      theme_minimal()
  })
  
  
  # ---- 7. Show recent Buy/Sell crossover events ----
  
  output$signals_table <- renderTable({
    df <- display_data()
    
    signal_rows <- df |>
      dplyr::filter(Signal %in% c("Buy", "Sell")) |>
      dplyr::select(Date, Close, Signal) |>
      utils::tail(10)
    
    if (nrow(signal_rows) == 0) {
      return(
        data.frame(
          Message = "No Buy or Sell crossover events in this date range."
        )
      )
    }
    
    signal_rows
  })
}


# ---- 8. Launch the Shiny application ----

shinyApp(ui = ui, server = server)
