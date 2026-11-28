# ADS-506: Assignment 5.1
# Name: Aishwarya Kuduvalli
# Shiny App Code

# Libraries 
library(shiny)
library(tidyverse)
library(fpp3)
library(urca)

# Loading the data + cleaning
wine <- read_csv("AustralianWines.csv", 
                 na = "*",
                 show_col_types = FALSE) |>
  rename_with(str_trim) |>
  fill(Rose, 
       .direction = "down") |>
  mutate(Month = mdy(str_replace(Month, "-", "-01-")) |>
           yearmonth()) |>
  pivot_longer(cols = -Month,
               names_to = "Varietal",
               values_to = "Sales") |>
  mutate(Varietal = str_to_title(Varietal)) |>
  as_tsibble(index = Month, key = Varietal)

# Shiny app UI
ui <- fluidPage(
  
  # Font + CSS
  tags$head(
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=DM+Sans:wght@400;500;600;700&display=swap"),
    
    tags$style(HTML("
      
      /* Body */
      body {
        background-color: #DCECF8;
        font-family: 'DM Sans', sans-serif;
        color: #243D60;}

      /* Layout container */
      .container-fluid {
        max-width: 1250px;
        margin: 0 auto;
        padding: 30px 25px;}

      
      /* Header or title */
      h1 {
        color: #243D60;
        font-weight: 600;
        font-size: 30px;
        text-align: center;}

      /* Subheader (class, assignment #) */
      .subheader {
        color: #6485A5;
        text-align: center;
        margin-bottom: 20px;}

      /* Font (DM Sans) */
      body, button, input, select, textarea,
      .form-control, .btn, .control-label, table {
        font-family: 'DM Sans', sans-serif;}

      /* Sidebar */
      .well {
        background-color: #FFFFFF;
        border: none;
        border-radius: 18px;
        padding: 25px 20px;
        box-shadow: none;}

      /* Sidebar header */
      .sideheader {
        font-weight: 700;
        font-size: 17px;
        margin-bottom: 20px;}

      /* Checkbox colors + margins */
      input[type='checkbox'] {
        accent-color: #243D60;}
      .checkbox {
        margin-bottom: 12px;}

      /* Slider */
      .irs--shiny .irs-bar {
        background: #E8EBED;
        border: none;}
      
      .irs--shiny .irs-handle {
        background: #243D60;
        border: none}
      
      .irs--shiny .irs-single, .irs--shiny {
        background: transparent;
        font-weight: 500;
        color: #243D60;}
        
      .irs--shiny .irs-line,
      .irs--shiny .irs-bar {
      background: #E8EBED;
      border: none;
      box-shadow: none;}

      /* Navigation tabs */
      .nav-tabs {
        display: flex;
        border-bottom: none;
        gap: 10px;
        margin-bottom: 22px;}
      .nav-tabs > li > a {
        background-color: #B8D6ED;
        color: #243D60;
        border: none;
        border-radius: 25px;
        padding: 10px 25px;}
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        background-color: #243D60;
        color: white;
        border: none;
        border-radius: 25px;}
      .nav-tabs > li > a:hover {
        background-color: #8FB6D8;
        border: none !important;}

      /* Cards */
      .box {
        background-color: #FFFFFF;
        border-radius: 18px;
        padding: 25px;
        margin-bottom: 20px;}

      .boxheader {
        font-weight: 700;
        font-size: 17px;
        text-align: center;
        margin-bottom: 15px;}

      .tablesubheader {
        color: #6485A5;
        font-size: 13px;
        text-align: center;}

      /* Center result tables */
      #modelspecifications table,
      #trainmetrics table,
      #validationmetrics table,
      #bestmodels {
        width: auto;
        margin-left: auto;
        margin-right: auto;}

      #modelspecifications th,
      #modelspecifications td,
      #trainmetrics th,
      #trainmetrics td,
      #validationmetrics th,
      #validationmetrics td,
      #bestmodels th,
      #bestmodels td {
        text-align: center;
        padding: 10px 12px;}

      /* Best model table */
      #bestmodels {
      width: fit-content;
      margin: 0 auto;
      background-color: #243D60;
      color: white;
      border-radius: 10px;
      overflow: hidden;
      padding: 5px 10px;}
    
      #bestmodels table {
        width: auto;
        margin: 0;}
      
      #bestmodels th,
      #bestmodels td {
        background-color: #243D60 !important;
        color: white !important;
        text-align: center;
        padding: 8px 15px;
        border-color: #456181;}
        
      /* Back-tick-type text */
      code {
        color: #243D60;
        background-color: #DCECF8;
        border-radius: 4px;
        padding: 2px 5px;}"))),
  
  # Header + subheader
  h1("Australian Wine Sales"),
  
  p("ADS 506: Applied Time Series Analysis",
    tags$br(),
    "Module 5, Assignment 5.1",
    class = "subheader"),
  
  # Sidebar and main content
  sidebarLayout(
    
    # Filters sidebar 
    sidebarPanel(width = 3,
      div(class = "sideheader",
          "Filters"),
      
      # Selecting varietals
      checkboxGroupInput(inputId = "varietals",
                         label = "Wine varietals",
                         choices = sort(unique(wine$Varietal)),
                         selected = "Fortified"),
      tags$hr(),
      
      # Date range
      dateRangeInput(inputId = "dates",
                     label = "Date range",
                     start = as.Date(min(wine$Month)),
                     end = as.Date(max(wine$Month)),
                     min = as.Date(min(wine$Month)),
                     max = as.Date(max(wine$Month)),
                     format = "M yyyy",
                     width = "100%"),
      tags$hr(),
      
      # Training period
      sliderInput(inputId = "trainingperiod",
                  label = "Training period (years)",
                  min = 3,
                  max = 14,
                  value = 10,
                  step = 1,
                  width = "100%",
                  ticks = FALSE),
      p(textOutput("traininguntil"),
        class = "tablesubheader"),
      tags$hr(),
      
      # Forecast horizon
      sliderInput(inputId = "forecasthorizon",
                  label = "Forecast horizon (months)",
                  min = 1,
                  max = 24,
                  value = 10,
                  step = 1,
                  width = "100%",
                  ticks = FALSE)),
    
    # Right (main) panels
    mainPanel(width = 9,
              tabsetPanel(
                
                # EDA
                tabPanel("EDA",
                         conditionalPanel(condition = "input.varietals.length > 0",
                                          div(class = "box",
                                              div(class = "boxheader",
                                                  "Historical Wine Sales"),
                                              plotOutput("sales", height = "400px")),
                                          
                                          div(class = "box",
                                              div(class = "boxheader",
                                                  "STL Decompositions"),
                                              plotOutput("stl", height = "450px")))),
                
                # Models
                tabPanel("Models",
                         conditionalPanel(condition = "input.varietals.length > 0",
                                          div(class = "box",
                                              div(class = "boxheader",
                                                  "Model Specifications"),
                                              tableOutput("modelspecifications")),
                                          
                                          div(class = "box",
                                              div(class = "boxheader",
                                                  "Training Metrics"),
                                              tableOutput("trainmetrics")),
                                          
                                          div(class = "box",
                                              div(class = "boxheader",
                                                  "Validation Metrics"),
                                              tableOutput("validationmetrics")),
                                          
                                          div(class = "box",
                                              div(class = "boxheader",
                                                  "Best Model by Wine Varietal"),
                                              p("Note: Using validation RMSE as the main evaluation metric",
                                                class = "tablesubheader"),
                                              tableOutput("bestmodels")))),
                
                # Forecast
                tabPanel("Forecasts",
                         conditionalPanel(condition = "input.varietals.length > 0",
                                          div(class = "box",
                                               div(class = "boxheader",
                                                   "Validation Forecasts"),
                                              plotOutput("validationforecasts", height = "500px")),
                                          
                                          div(class = "box",
                                          div(class = "boxheader",
                                              "Future Forecasts"),
                                          plotOutput("futureforecasts", height = "500px")))),
              
                # About
                tabPanel("About",
                           div(class = "box",
                               div(class = "boxheader",
                                   "App Notes"),
                               
                               p("The dataset used for this application,", tags$code("AustralianWines.csv"), 
                               ", contains monthly Australian wine sales data (units: thousands of litres) 
                               from 1980 to 1994, and covers 6 wine varietals:",
                                 tags$code("Fortified"), ",",
                                 tags$code("Red"), ",",
                                 tags$code("Rose"), ",",
                                 tags$code("Sparkling"), ",",
                                 tags$code("Sweet White"), ", and ", tags$code("Dry White"), ". It was accessed
                                through ADS-506: Applied Time Series Analysis as part of the course materials.",
                               
                               tags$br(),
                               tags$br(),
                               
                               "Users can view historical wine sales visualizations, STL decompositions, 
                               model specifications, corresponding training and validation accuracy metrics, the 
                               best-performing model (as determined by validation RMSE), as well as validation and 
                               future forecasts. The data may be filtered by wine varietal, date range, 
                               training period (in years), and forecast horizon (in months). The results of 3
                               forecasting models are shown: TSLM (trend + seasonal components), ETS with auto-selection,
                               and ARIMA with auto-selection.", 
                               
                               tags$br(),
                               tags$br(),
                               
                               "Tools and resources used to create this application include: Lab 5 and other course materials,", 
                               tags$em("Mastering Shiny"), "by Hadley Wickham (2021)", tags$em("Forecasting: Principles and Practice"), 
                               "(3rd edition) by Rob J. Hyndman and George Athanasopoulos (2021), ChatGPT / Codex, Stack Overflow, 
                               and general R documentation. ChatGPT / Codex assisted with CSS, trouble-shooting, debugging, code review, 
                               and revision.")))))))
                               

  
# Server
server <- function(input, output, session) {
  
  # Filtering with wine varietals + dates
  filtered <- reactive({req(input$varietals, input$dates)
    wine |>
      filter(Varietal %in% input$varietals,
             Month >= yearmonth(input$dates[1]),
             Month <= yearmonth(input$dates[2])) })
  
  # Historical sales
  output$sales <- renderPlot({
    req(filtered())
    
    filtered() |>
      ggplot(aes(x = Month, y = Sales, color = Varietal)) +
      geom_line() +
      facet_wrap(~Varietal, scales = "free_y", ncol = 1) +
      labs(color = "Varietal") +
      theme_minimal()})
  
  # STL decompositions 
  output$stl <- renderPlot({req(filtered())
    filtered() |>
      model(STL(Sales ~ season(window = "periodic"))) |>
      components() |>
      autoplot() + scale_color_discrete(name = "Varietal",
                                        labels = function(x) sub("/.*", "", x)) + theme_minimal()})
  
  # Training / validation split 
  split <- reactive({data <- filtered()

    # Training threshold
    months <- sort(unique(data$Month))
    trainingmonths <- input$trainingperiod * 12
    
    req(trainingmonths < length(months))
    endtrain <- months[trainingmonths]
    
    training <- data |> filter(Month <= endtrain)
    validation <- data |> filter(Month > endtrain)
    list(training = training,
         validation = validation)})
  
  # Training until sub-header
  output$traininguntil <- renderText({
    endtrain <- max(split()$training$Month)
    paste("Training until", format(as.Date(endtrain), "%B %Y"))})
  
  # Models
  models <- reactive({
    
    split()$training |>
      model(TSLM = TSLM(Sales ~ trend() + season()),
            ETS = ETS(Sales),
            ARIMA = ARIMA(Sales))})
  
  # Model specifications
  output$modelspecifications <- renderTable({
    fits <- models()
    tibble(Varietal = fits$Varietal,
           TSLM = "Trend + Season",
           ETS = gsub("^<|>$", "", format(fits$ETS)),
           ARIMA = gsub("^<|>$", "", format(fits$ARIMA)))}, striped = FALSE)

  # Training metrics
  output$trainmetrics <- renderTable({
    models() |>
      accuracy() |>
      select(Varietal, Model = .model, RMSE, MAE, MAPE, MPE) |>
      mutate(across(c(RMSE, MAE, MAPE, MPE), ~round(.x, 3))) |>
      arrange(Varietal, factor(Model, levels = c("TSLM", "ETS", "ARIMA")))}, striped = FALSE)
  
  # Validation metrics
  validationmetrics <- reactive({
    
    # Validation months + forecasts
    validationmonths <- n_distinct(split()$validation$Month)
    
    validationforecasts <- models() |>
      forecast(h = validationmonths)
    
    # Metrics table
    validationforecasts |>
      accuracy(filtered()) |>
      select(Varietal, Model = .model, RMSE, MAE, MAPE, MPE) |>
      arrange(Varietal, factor(Model, levels = c("TSLM", "ETS", "ARIMA")))})
  
    output$validationmetrics <- renderTable({
    validationmetrics() |>
      mutate(across(c(RMSE, MAE, MAPE, MPE), ~round(.x, 3)))}, striped = FALSE)
  
  # Best model
  output$bestmodels <- renderTable({
    validationmetrics() |>
      group_by(Varietal) |>
      slice_min(RMSE, n = 1, with_ties = FALSE) |>
      ungroup() |> transmute(Varietal, `Best Model` = Model, 
                             `Validation RMSE` = round(RMSE, 3))}, striped = FALSE)
  
  # Validation forecasts
  output$validationforecasts <- renderPlot({
    
    # Validation months + forecasts
    validationmonths <- n_distinct(split()$validation$Month)
    validationforecasts <- models() |> forecast(h = validationmonths)
    
    # Plot with 80% and 95% confidence intervals 
    validationforecasts |>
      autoplot(split()$validation, level = c(80, 95)) +
      facet_grid(.model ~ Varietal, scales = "free_y") +
      labs(color = "Model",
           fill = "Model") + 
      guides(fill_ramp = guide_legend(title = "Level")) + theme_minimal()})
  
  # Future forecasts
  output$futureforecasts <- renderPlot({
    
    # Re-fitting models on full dataset
    futuremodels <- filtered() |>
      model(TSLM = TSLM(Sales ~ trend() + season()),
            ETS = ETS(Sales),
            ARIMA = ARIMA(Sales))
    
    # Future forecasts
    futureforecasts <- futuremodels |>
      forecast(h = input$forecasthorizon)
    
    # Plot with 80% and 95% confidence intervals
    futureforecasts |>
      autoplot(filtered(), level = c(80, 95)) +
      facet_grid(.model ~ Varietal, scales = "free_y") +
      labs(color = "Model",
           fill = "Model") + 
      guides(fill_ramp = guide_legend(title = "Level")) + theme_minimal()})}

# Building + launching app
shinyApp(ui, server)
