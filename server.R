# server.R
shinyServer(function(input, output, session) {
  
  # Reactive data filter
  filtered_data <- reactive({
    inflation_long %>%
      filter(
        Country == input$country,
        Year >= input$years[1],
        Year <= input$years[2],
        Inflation >= input$inflation_range[1],
        Inflation <= input$inflation_range[2]
      )
  })
  
  # --- Volatility Analysis ---
  output$volatility_plot <- renderPlotly({
    data <- filtered_data() %>% arrange(Year)
    if (nrow(data) < 3) return(plotly_empty(type = "scatter", mode = "markers"))
    
    # Rolling standard deviation (5-year window)
    data$roll_sd <- zoo::rollapply(data$Inflation, width = 5, FUN = sd, 
                                    fill = NA, align = "right")
    
    plot_ly(data, x = ~Year) %>%
      add_trace(y = ~Inflation, name = "Inflation Rate", type = "scatter",
                mode = "lines+markers", yaxis = "y",
                line = list(color = "#1f77b4"),
                marker = list(size = 6)) %>%
      add_trace(y = ~roll_sd, name = "Volatility (Rolling SD)", type = "scatter",
                mode = "lines", yaxis = "y2",
                line = list(color = "#ff7f0e", dash = "dash")) %>%
      layout(
        title = paste("Inflation & Volatility –", input$country),
        yaxis = list(title = "Inflation Rate (%)"),
        yaxis2 = list(overlaying = "y", side = "right", title = "Volatility (SD)"),
        hovermode = "closest"
      )
  })
  
  output$volatility_text <- renderPrint({
    data <- filtered_data()
    if (nrow(data) < 2) return(cat("Insufficient data for volatility analysis.\n"))
    
    changes <- diff(data$Inflation)
    vol <- sd(changes, na.rm = TRUE)
    
    cat("Volatility Analysis\n")
    cat("===================\n")
    cat("Standard deviation of annual changes:", round(vol, 2), "%\n")
    cat("Classification: ")
    if (vol > 10) cat("EXTREME volatility\n")
    else if (vol > 5) cat("HIGH volatility\n")
    else if (vol > 2) cat("MODERATE volatility\n")
    else cat("LOW volatility (stable prices)\n")
  })
  
  # --- Inflation Forecast ---
  output$forecast_plot <- renderPlotly({
    data <- filtered_data() %>% arrange(Year)
    if (nrow(data) < 5) return(plotly_empty(type = "scatter"))
    
    ts_data <- ts(data$Inflation, start = min(data$Year), frequency = 1)
    
    # Use ETS if enough data; otherwise fallback to linear trend
    if (nrow(data) >= 10) {
      fit <- ets(ts_data)
      fc <- forecast(fit, h = 3, level = 95)
    } else {
      # Simple linear forecast
      fit <- lm(Inflation ~ Year, data = data)
      future_years <- (max(data$Year) + 1):(max(data$Year) + 3)
      fc <- list(
        mean = predict(fit, newdata = data.frame(Year = future_years)),
        upper = cbind(NA, NA, NA),
        lower = cbind(NA, NA, NA)
      )
    }
    
    fc_years <- (max(data$Year) + 1):(max(data$Year) + 3)
    
    p <- plot_ly() %>%
      add_trace(x = data$Year, y = data$Inflation, name = "Historical",
                type = "scatter", mode = "lines+markers",
                line = list(color = "#1f77b4"),
                marker = list(size = 6)) %>%
      add_trace(x = fc_years, y = as.numeric(fc$mean), name = "Forecast",
                type = "scatter", mode = "lines+markers",
                line = list(color = "#ff7f0e", dash = "dash"),
                marker = list(symbol = "diamond", size = 8))
    
    # Add confidence intervals if available
    if (!is.na(fc$upper[1, 1])) {
      p <- p %>%
        add_trace(x = fc_years, y = fc$upper[, 1], name = "Upper 95% CI",
                  type = "scatter", mode = "lines", 
                  line = list(color = "gray", width = 0.5),
                  showlegend = FALSE) %>%
        add_trace(x = fc_years, y = fc$lower[, 1], name = "Lower 95% CI",
                  type = "scatter", mode = "lines",
                  line = list(color = "gray", width = 0.5),
                  fill = "tonexty", fillcolor = "rgba(128,128,128,0.3)",
                  showlegend = FALSE)
    }
    
    p %>% layout(
      title = paste("3-Year Inflation Forecast –", input$country),
      xaxis = list(title = "Year"),
      yaxis = list(title = "Inflation Rate (%)"),
      hovermode = "closest"
    )
  })
  
  output$forecast_text <- renderPrint({
    data <- filtered_data() %>% arrange(Year)
    if (nrow(data) < 5) return(cat("Need at least 5 years of data to forecast.\n"))
    
    ts_data <- ts(data$Inflation, start = min(data$Year), frequency = 1)
    
    if (nrow(data) >= 10) {
      fit <- ets(ts_data)
      fc <- forecast(fit, h = 3, level = 95)
      fc_years <- (max(data$Year) + 1):(max(data$Year) + 3)
      cat("Forecast Method: Exponential Smoothing (ETS)\n\n")
      for (i in 1:3) {
        cat(sprintf("Year %d: %.2f%% (95%% CI: %.2f%% to %.2f%%)\n",
                    fc_years[i], fc$mean[i], fc$lower[i, 1], fc$upper[i, 1]))
      }
    } else {
      fit <- lm(Inflation ~ Year, data = data)
      future_years <- (max(data$Year) + 1):(max(data$Year) + 3)
      preds <- predict(fit, newdata = data.frame(Year = future_years))
      cat("Forecast Method: Linear Trend (limited data)\n\n")
      for (i in 1:3) {
        cat(sprintf("Year %d: %.2f%%\n", future_years[i], preds[i]))
      }
      cat("\nNote: Based on linear trend only; interpret with caution.\n")
    }
  })
  
  # --- Data Overview ---
  output$inflation_plot <- renderPlotly({
    data <- filtered_data() %>% arrange(Year)
    if (nrow(data) == 0) return(plotly_empty())
    
    p <- plot_ly(data, x = ~Year, y = ~Inflation, type = "scatter",
                 mode = "lines+markers", name = "Inflation",
                 line = list(color = "#1f77b4", width = 1.5),
                 marker = list(size = 6)) %>%
      layout(
        title = paste("Inflation Rate –", input$country),
        xaxis = list(title = "Year"),
        yaxis = list(title = "Inflation Rate (%)"),
        hovermode = "closest"
      )
    
    if (nrow(data) > 2) {
      trend <- lm(Inflation ~ Year, data = data)
      data$trend <- predict(trend)
      p <- p %>% add_trace(y = ~trend, name = "Trend",
                           mode = "lines", line = list(dash = "dash", color = "red"))
    }
    p
  })
  
  output$summary_stats <- renderTable({
    data <- filtered_data()
    if (nrow(data) == 0) return(data.frame(Statistic = "No data", Value = "N/A"))
    
    data.frame(
      Statistic = c("Mean Inflation", "Median Inflation", "Std Deviation",
                    "Minimum", "Maximum", "Latest Value"),
      Value = c(
        round(mean(data$Inflation), 2),
        round(median(data$Inflation), 2),
        round(sd(data$Inflation), 2),
        round(min(data$Inflation), 2),
        round(max(data$Inflation), 2),
        round(data$Inflation[which.max(data$Year)], 2)
      )
    )
  })
  
  output$data_table <- renderTable({
    filtered_data() %>% arrange(desc(Year)) %>% select(Year, Inflation)
  })
})