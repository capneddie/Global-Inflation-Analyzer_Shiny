# ui.R
shinyUI(fluidPage(
  titlePanel("Global Inflation Analyzer"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("country", "Select Country:",
                  choices = country_choices,   # from global.R
                  selected = "United States"),
      
      sliderInput("inflation_range", "Inflation Rate Range (%):",
                  min = -50, max = 500, value = c(-10, 30), step = 1),
      
      sliderInput("years", "Analysis Period:",
                  min = 1960, max = 2024, value = c(2000, 2024), 
                  step = 1, sep = ""),
      
      hr(),
      h4("Documentation"),
      p("Select a country and adjust filters to analyze inflation."),
      p("The Volatility tab shows price stability over time."),
      p("The Forecast tab predicts future inflation with confidence intervals."),
      p("Data source: World Bank, indicator FP.CPI.TOTL.ZG")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Volatility Analysis",
                 plotlyOutput("volatility_plot"),
                 br(),
                 verbatimTextOutput("volatility_text")),
        
        tabPanel("Inflation Forecast",
                 plotlyOutput("forecast_plot"),
                 br(),
                 verbatimTextOutput("forecast_text")),
        
        tabPanel("Data Overview",
                 plotlyOutput("inflation_plot"),
                 br(),
                 tableOutput("summary_stats")),
        
        tabPanel("Raw Data",
                 tableOutput("data_table"))
      )
    )
  )
))