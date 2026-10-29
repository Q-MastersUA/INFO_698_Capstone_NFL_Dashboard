# title: "Initial NFL Dashboard"
# author: "Quenten Masters"
# date: "`r Sys.Date()`"

  
## Loading Libraries 
library(shiny)
library(tidyverse)
library(DT)
library(readr)
library(plotly)

# Connect the Source to my Functions R Script
getwd()
source("R_Scripts/Calculating_Similarities.R")

df_combined <- read_csv("Data/Cleaned_Data/Combined_Data.csv")


## Making Sure that only unique Player values are used 

all_players <- sort(unique(df_combined$player))
all_positions <- sort(unique(df_combined$pos))

# -----
# Building the Initial UI Layout Template
# -----
ui <- fluidPage(
  titlePanel("NFL Prospect Similarity & Comp Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Prospect Configuration"),
      
      # Position Filter Selector
      selectInput("pos_input", "Select Position Group:", 
                  choices = all_positions, selected = "WR"),
      
      # Target Prospect Selector (Dynamically filters based on position)
      uiOutput("player_selector_ui"),
      
      hr(),
      helpText("Select a position and prospect to find the top 5 historical similarity comps based on on-field stats or athletic combine data.")
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Statistical Comps", 
                 br(),
                 h4("Top 5 Comps by On-Field Production Statistics"),
                 DTOutput("stat_table")
        ),
        tabPanel("Athletic Testing Comps", 
                 br(),
                 h4("Top 5 Comps by Combine & Athletic Testing"),
                 DTOutput("athletic_table")
        )
      )
    )
  )
)

# ---------------------------------------------------------------------
# Server Logic
# ---------------------------------------------------------------------
server <- function(input, output, session) {
  
  # Dynamic player dropdown filtered by chosen position group
  output$player_selector_ui <- renderUI({
    filtered_players <- df_combined %>% 
      filter(pos == input$pos_input) %>% 
      distinct(player) %>% 
      pull(player) %>% 
      sort()
    
    selectInput("player_input", "Select Target Prospect:", 
                choices = filtered_players, 
                selected = if("Zay Jones" %in% filtered_players) "Zay Jones" else filtered_players[1])
  })
  
  # Reactive calculation for Statistical Comps
  stat_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    tryCatch({
      get_stat_comps(
        target_player = input$player_input, 
        df = df_combined, 
        position_filter = input$pos_input
      )
    }, error = function(e) {
      NULL
    })
  })
  
  # Reactive calculation for Athletic Comps
  athletic_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    tryCatch({
      get_athletic_comps(
        target_player = input$player_input, 
        df = df_combined, 
        position_filter = input$pos_input
      )
    }, error = function(e) {
      NULL
    })
  })
  
  # Render Statistical DT Table
  output$stat_table <- renderDT({
    res <- stat_comps_react()
    validate(need(!is.null(res), "No statistical data available for this selection."))
    datatable(res, options = list(pageLength = 5, dom = 't'), rownames = FALSE) %>%
      formatRound(columns = c("stat_similarity"), digits = 1)
  })
  
  # Render Athletic DT Table
  output$athletic_table <- renderDT({
    res <- athletic_comps_react()
    validate(need(!is.null(res), "No athletic/combine data available for this selection."))
    datatable(res, options = list(pageLength = 5, dom = 't'), rownames = FALSE) %>%
      formatRound(columns = c("athletic_similarity"), digits = 1)
  })
}

# Run the Shiny App
shinyApp(ui = ui, server = server)


##-----------
# UI test Number 2
##-----------

ui_2 <- fluidPage(
  titlePanel("NFL Prospect Similarity & Comp Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Prospect Configuration"),
      selectInput("pos_input", "Select Position Group:", choices = all_positions, selected = "WR"),
      uiOutput("player_selector_ui"),
      hr(),
      helpText("Explore statistical and athletic comparison tables alongside interactive radar profile charts.")
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Statistical Comps", 
                 br(),
                 h4("Top 5 Comps by On-Field Production Statistics"),
                 DTOutput("stat_table"),
                 br(),
                 h4("Visual Profile Comparison (Target vs. #1 Comp)"),
                 plotlyOutput("stat_radar_plot")
        ),
        tabPanel("Athletic Testing Comps", 
                 br(),
                 h4("Top 5 Comps by Combine & Athletic Testing"),
                 DTOutput("athletic_table"),
                 br(),
                 h4("Visual Profile Comparison (Target vs. #1 Comp)"),
                 plotlyOutput("athletic_radar_plot")
        )
      )
    )
  )
)

# ---------------------------------------------------------------------
# Server Logic
# ---------------------------------------------------------------------
server_2 <- function(input, output, session) {
  
  output$player_selector_ui <- renderUI({
    filtered_players <- df_combined %>% 
      filter(pos == input$pos_input) %>% 
      distinct(player) %>% 
      pull(player) %>% 
      sort()
    
    selectInput("player_input", "Select Target Prospect:", 
                choices = filtered_players, 
                selected = if("Zay Jones" %in% filtered_players) "Zay Jones" else filtered_players[1])
  })
  
  # Reactive Datasets
  stat_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    tryCatch(get_stat_comps(input$player_input, df_combined, input$pos_input), error = function(e) NULL)
  })
  
  athletic_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    tryCatch(get_athletic_comps(input$player_input, df_combined, input$pos_input), error = function(e) NULL)
  })
  
  # Render Tables
  output$stat_table <- renderDT({
    res <- stat_comps_react()
    validate(need(!is.null(res), "No statistical data available."))
    datatable(res, options = list(pageLength = 5, dom = 't'), selection = 'single', rownames = FALSE) %>%
      formatRound(columns = c("stat_similarity"), digits = 1)
  })
  
  output$athletic_table <- renderDT({
    res <- athletic_comps_react()
    validate(need(!is.null(res), "No athletic data available."))
    datatable(res, options = list(pageLength = 5, dom = 't'), selection = 'single', rownames = FALSE) %>%
      formatRound(columns = c("athletic_similarity"), digits = 1)
  })
  
  # Render Statistical Radar Plot against the #1 Comp
  output$stat_radar_plot <- renderPlotly({
    res <- stat_comps_react()
    validate(need(!is.null(res) && nrow(res) > 0, "Select a valid player to display radar chart."))
    
    top_comp_name <- res$player[1] # Automatically compares against the #1 closest comp
    metrics_to_plot <- c("receptions", "yards", "yards_per_reception", "yards_per_route_run", "drop_rate")
    
    plot_player_radar(
      target_player = input$player_input, 
      comp_player = top_comp_name, 
      df = df_combined, 
      metrics = metrics_to_plot
    )
  })
  
  # Render Athletic Radar Plot against the #1 Comp
  output$athletic_radar_plot <- renderPlotly({
    res <- athletic_comps_react()
    validate(need(!is.null(res) && nrow(res) > 0, "Select a valid player to display radar chart."))
    
    top_comp_name <- res$player[1] # Automatically compares against the #1 closest comp
    metrics_to_plot <- c("height_in", "wt", "ras", "forty_yard_dash", "vert", "broad")
    
    plot_player_radar(
      target_player = input$player_input, 
      comp_player = top_comp_name, 
      df = df_combined, 
      metrics = metrics_to_plot
    )
  })
}

shinyApp(ui = ui_2, server = server_2)

