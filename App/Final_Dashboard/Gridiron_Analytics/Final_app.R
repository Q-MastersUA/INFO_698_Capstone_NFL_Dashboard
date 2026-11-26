# title: "Gridiron Analytics Dashboard"
# author: "Quenten Masters"
# date: "`r Sys.Date()`"


## Loading Libraries 
library(shiny)
library(tidyverse)
library(DT)
library(readr)
library(plotly)
library(bslib)

# Connect the Source to my Functions R Script
source("R_Scripts/Calculating_Similarities.R")

df_combined <- read_csv("Data/Cleaned_Data/Combined_Data.csv") %>%
  mutate(
    pos = str_trim(pos),
    height_in = if ("ht" %in% colnames(.)) parse_height_to_inches(ht) else NA_real_
  )

# 2. Define get_pos_metrics() (supports WR, RB, DT, DE, QB)
get_pos_metrics <- function(position_filter, df) {
  pos_map <- list(
    "WR" = c("receptions", "yards", "yards_per_reception", 
             "yards_per_route_run", "avg_depth_of_target", "drop_rate"),
    "RB" = c("yards_per_attempt", "rushing_grade", "yards_ac_attempt", 
             "missed_tackles_forced_per_run", "ten_plus_yd_runs", "elusiveness_rating"),
    "DT" = c("pass_rush_grade", "pass_rush_percentage", "win_percentage", "tps_pass_rush_percenage", "tps_win_percentage",
             "rush_defense_grade", "stop_percentage"),
    "DE" = c("pass_rush_grade", "pass_rush_percentage", "win_percentage", "tps_pass_rush_percenage", "tps_win_percentage",
             "run_defense_grade", "stop_percentage", "sacks", "qb_hits"),
    "QB" = c("completion_percentage", "big_time_throw", "turnover_worthy_play_percentage", "average_depth_of-target",
             "adjusted_competion", "pressure_to_sack", "time_to_throw", "passer_rating")
  )
  
  valid_metrics <- intersect(pos_map[[position_filter]], colnames(df))
  
  # Automatic fallback for DE, QB, or any position with different column names
  if (length(valid_metrics) < 3) {
    pos_sub <- df %>% filter(pos == position_filter)
    exclude_cols <- c(
      "draft_year", "draft0year", "draft_round", "draft_rd", "pick", "age",
      "ht", "height_in", "wt", "ras", "forty_yard_dash", "twenty_yard_split", 
      "ten_yard_split", "vert", "broad", "shuttle", "three_cone", "arm", "hand", "bench"
    )
    num_cols <- colnames(pos_sub)[sapply(pos_sub, is.numeric)]
    candidate_cols <- setdiff(num_cols, exclude_cols)
    valid_metrics <- candidate_cols[sapply(candidate_cols, function(col) {
      sum(!is.na(pos_sub[[col]])) > 2
    })]
  }
  return(head(valid_metrics, 6))
}

# 3. Override plot_player_radar() so it accepts position_filter and overlaps cleanly
plot_player_radar <- function(target_player, comp_player, df, position_filter, metrics, metric_labels = NULL) {
  
  pos_df <- df %>% 
    filter(pos == position_filter) %>% 
    distinct(player, .keep_all = TRUE)
  
  valid_metrics <- intersect(metrics, colnames(pos_df))
  validate(
    need(length(valid_metrics) >= 3, 
         paste("Not enough matching columns for radar chart. Found:", paste(valid_metrics, collapse = ", ")))
  )
  
  raw_subset <- pos_df %>%
    filter(player %in% c(target_player, comp_player)) %>%
    select(player, all_of(valid_metrics))
  
  validate(need(nrow(raw_subset) == 2, "Could not find both players in the selected position group."))
  
  # Invert lower-is-better metrics
  inverted_cols <- c("forty_yard_dash", "twenty_yard_split", "ten_yard_split", 
                     "shuttle", "three_cone", "drop_rate", "fumbles", 
                     "turnover_worthy_play_percentage", "pressure_to_sack")
  for (col in intersect(valid_metrics, inverted_cols)) {
    pos_df[[col]] <- -1 * pos_df[[col]]
  }
  
  # Normalize 0 to 1 across the full position group and impute NAs
  norm_df <- pos_df %>% 
    select(player, all_of(valid_metrics)) %>% 
    mutate(across(-player, ~ {
      min_val <- min(., na.rm = TRUE)
      max_val <- max(., na.rm = TRUE)
      if (is.na(min_val) || min_val == max_val) return(rep(0.5, n()))
      scaled <- (. - min_val) / (max_val - min_val)
      ifelse(is.na(scaled), 0.5, scaled)
    }))
  
  target_vals <- norm_df %>% filter(player == target_player) %>% select(-player) %>% as.numeric()
  comp_vals   <- norm_df %>% filter(player == comp_player)   %>% select(-player) %>% as.numeric()
  
  target_raw <- raw_subset %>% filter(player == target_player) %>% select(-player) %>% as.numeric()
  comp_raw   <- raw_subset %>% filter(player == comp_player)   %>% select(-player) %>% as.numeric()
  
  categories <- if (!is.null(metric_labels)) metric_labels else valid_metrics
  theta_closed <- c(categories, categories[1])
  
  plot_ly(type = 'scatterpolar', mode = 'lines+markers', fill = 'toself') %>%
    add_trace(
      r = c(target_vals, target_vals[1]),
      theta = theta_closed,
      name = target_player,
      fillcolor = 'rgba(95, 158, 160, 0.35)',
      line = list(color = 'rgba(95, 158, 160, 1)', width = 2),
      marker = list(color = 'rgba(95, 158, 160, 1)', size = 6),
      hoverinfo = "text",
      text = paste0("<b>", target_player, "</b><br>",
                    theta_closed, ": ", round(c(target_raw, target_raw[1]), 2))
    ) %>%
    add_trace(
      r = c(comp_vals, comp_vals[1]),
      theta = theta_closed,
      name = comp_player,
      fillcolor = 'rgba(255, 193, 7, 0.35)',
      line = list(color = 'rgba(218, 165, 32, 1)', width = 2),
      marker = list(color = 'rgba(218, 165, 32, 1)', size = 6),
      hoverinfo = "text",
      text = paste0("<b>", comp_player, "</b><br>",
                    theta_closed, ": ", round(c(comp_raw, comp_raw[1]), 2))
    ) %>%
    layout(
      polar = list(radialaxis = list(visible = TRUE, range = c(0, 1))),
      showlegend = TRUE,
      margin = list(t = 30, b = 30)
    )
}

# =====================================================================
# UI Definition (4-Tab Dashboard)
# =====================================================================
ui <- fluidPage(
  theme = bs_theme(preset = "brite"),
  titlePanel("NFL Prospect Similarity & Comp Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Prospect Configuration"),
      selectInput("pos_input", "Select Position Group:", 
                  choices = c("Wide Receiver" = "WR", 
                              "Running Back" = "RB", 
                              "Defensive Tackle" = "DT",
                              "Defensive End" = "DE",
                              "Quarterbacks" = "QB"), 
                  selected = "WR"),
      uiOutput("player_selector_ui"),
      hr(),
      actionButton("go_to_custom", "Enter Custom Prospect Data", 
                   icon = icon("plus"), width = "100%", class = "btn-info"),
      hr(),
      helpText("Explore statistical, athletic, and overall comparison tables alongside interactive radar profile charts. Click any row in a table to update the radar chart.")
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(id = "main_tabs", 
                  
                  # Tab 1: Stats Comp
                  tabPanel("Stats Comp", value = "stat_tab",
                           br(),
                           h4("Selected Prospect Production Profile"),
                           DTOutput("target_stat_table"),
                           br(),
                           h4("Top 5 Comps by On-Field Production Statistics"),
                           DTOutput("stat_table"),
                           br(),
                           h4("Visual Profile Comparison (Target vs. Selected Comp)"),
                           plotlyOutput("stat_radar_plot")
                  ),
                  
                  # Tab 2: Athletic Comp
                  tabPanel("Athletic Comp", value = "ath_tab",
                           br(),
                           h4("Selected Prospect Athletic Profile"),
                           DTOutput("target_ath_table"),
                           br(),
                           h4("Top 5 Comps by Combine & Athletic Testing"),
                           DTOutput("athletic_table"),
                           br(),
                           h4("Visual Profile Comparison (Target vs. Selected Comp)"),
                           plotlyOutput("athletic_radar_plot")
                  ),
                  
                  # Tab 3: Overall Comps
                  tabPanel("Overall Comps", value = "overall_tab",
                           br(),
                           h4("Selected Prospect Profile"),
                           DTOutput("target_overall_table"),
                           br(),
                           fluidRow(
                             column(6, h4("Top 5 Overall Comps (Production + Athletic)")),
                             column(6, sliderInput("overall_stat_weight", 
                                                   "Production Weight (vs. Athletic):", 
                                                   min = 0, max = 1, value = 0.5, step = 0.1, width = "100%"))
                           ),
                           DTOutput("overall_table"),
                           br(),
                           h4("Visual Profile Comparison (Target vs. Selected Comp)"),
                           fluidRow(
                             column(6, h5("Statistical Profile"), plotlyOutput("overall_stat_radar")),
                             column(6, h5("Athletic Profile"), plotlyOutput("overall_ath_radar"))
                           )
                  ),
                  
                  # Tab 4: Custom Player Entry
                  tabPanel("Custom Player Entry", value = "custom_tab",
                           br(),
                           h4("Create Custom Prospect Profile"),
                           fluidRow(
                             column(4, textInput("custom_name", "Player Name:", "Custom Prospect")),
                             column(4, selectInput("custom_pos", "Position:", 
                                                   choices = c("WR", "RB", "DT", "DE", "QB"), selected = "WR"))
                           ),
                           hr(),
                           h4("Enter Statistics"),
                           uiOutput("custom_stat_inputs"), 
                           hr(),
                           h4("Enter Athletic Testing"),
                           uiOutput("custom_ath_inputs"),
                           br(),
                           actionButton("submit_custom", "Calculate Comps for Custom Player", class = "btn-primary"),
                           hr(),
                           h4("Custom Prospect Results"),
                           fluidRow(
                             column(6, h5("Top 5 Statistical Comps"), DTOutput("custom_stat_table")),
                             column(6, h5("Top 5 Athletic Comps"), DTOutput("custom_ath_table"))
                           ),
                           br(),
                           fluidRow(
                             column(6, h5("Stat Profile (vs Selected Comp)"), plotlyOutput("custom_stat_radar")),
                             column(6, h5("Athletic Profile (vs Selected Comp)"), plotlyOutput("custom_ath_radar"))
                           )
                  )
      )
    )
  )
)

# =====================================================================
# Server Logic (4-Tab Dashboard)
# =====================================================================
server <- function(input, output, session) {
  
  output$player_selector_ui <- renderUI({
    req(input$pos_input)
    filtered_players <- df_combined %>% 
      filter(pos == input$pos_input) %>% 
      distinct(player) %>% 
      pull(player) %>% 
      sort()
    
    selectInput("player_input", "Select Target Prospect:", 
                choices = filtered_players, 
                selected = if ("Zay Jones" %in% filtered_players) "Zay Jones" else filtered_players[1])
  })
  
  # Moved out of renderUI so all three target tables can use it
  target_player_react <- reactive({
    req(input$player_input, input$pos_input)
    df_combined %>%
      filter(pos == input$pos_input, player == input$player_input) %>%
      slice(1)
  })
  
  # --- SELECTED TARGET PLAYER TABLES ---
  
  output$target_stat_table <- renderDT({
    row_df <- target_player_react()
    validate(need(nrow(row_df) > 0, "No data available for selected player."))
    
    stat_cols <- get_pos_metrics(input$pos_input, df_combined)
    display_df <- row_df %>%
      select(any_of(c("player", "draft_year", "pos", "college_name", stat_cols)))
    
    datatable(display_df, 
              options = list(dom = 't', scrollX = TRUE, ordering = FALSE), 
              selection = 'none', rownames = FALSE)
  })
  
  output$target_ath_table <- renderDT({
    row_df <- target_player_react()
    validate(need(nrow(row_df) > 0, "No data available for selected player."))
    
    ath_cols <- c("height_in", "wt", "ras", "forty_yard_dash", 
                  "ten_yard_split", "vert", "broad", "shuttle", "three_cone")
    display_df <- row_df %>%
      select(any_of(c("player", "draft_year", "pos", "college_name", ath_cols)))
    
    datatable(display_df, 
              options = list(dom = 't', scrollX = TRUE, ordering = FALSE), 
              selection = 'none', rownames = FALSE)
  })
  
  output$target_overall_table <- renderDT({
    row_df <- target_player_react()
    validate(need(nrow(row_df) > 0, "No data available for selected player."))
    
    stat_cols <- get_pos_metrics(input$pos_input, df_combined)
    ath_cols  <- c("height_in", "wt", "ras", "forty_yard_dash", "vert", "broad")
    display_df <- row_df %>%
      select(any_of(c("player", "draft_year", "pos", "college_name", stat_cols, ath_cols)))
    
    datatable(display_df, 
              options = list(dom = 't', scrollX = TRUE, ordering = FALSE), 
              selection = 'none', rownames = FALSE)
  })
  
  # --- COMP TABLES & RADAR PLOTS ---
  
  stat_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    tryCatch(get_stat_comps(input$player_input, df_combined, input$pos_input), error = function(e) NULL)
  })
  
  athletic_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    tryCatch(get_athletic_comps(input$player_input, df_combined, input$pos_input), error = function(e) NULL)
  })
  
  output$stat_table <- renderDT({
    res <- stat_comps_react()
    validate(need(!is.null(res), "No statistical data available."))
    datatable(res, options = list(pageLength = 5, dom = 't', scrollX = TRUE), 
              selection = list(mode = 'single', selected = 1), rownames = FALSE) %>%
      formatRound(columns = c("stat_similarity"), digits = 1)
  })
  
  output$athletic_table <- renderDT({
    res <- athletic_comps_react()
    validate(need(!is.null(res), "No athletic data available."))
    datatable(res, options = list(pageLength = 5, dom = 't', scrollX = TRUE), 
              selection = list(mode = 'single', selected = 1), rownames = FALSE) %>%
      formatRound(columns = c("athletic_similarity"), digits = 1)
  })
  
  output$stat_radar_plot <- renderPlotly({
    res <- stat_comps_react()
    validate(need(!is.null(res) && nrow(res) > 0, "Select a valid player to display radar chart."))
    
    selected_row <- input$stat_table_rows_selected
    if (is.null(selected_row) || selected_row > nrow(res)) selected_row <- 1
    
    comp_name <- res$player[selected_row]
    metrics_to_plot <- get_pos_metrics(input$pos_input, df_combined)
    
    plot_player_radar(target_player = input$player_input, comp_player = comp_name, 
                      df = df_combined, position_filter = input$pos_input, metrics = metrics_to_plot)
  })
  
  output$athletic_radar_plot <- renderPlotly({
    res <- athletic_comps_react()
    validate(need(!is.null(res) && nrow(res) > 0, "Select a valid player to display radar chart."))
    
    selected_row <- input$athletic_table_rows_selected
    if (is.null(selected_row) || selected_row > nrow(res)) selected_row <- 1
    
    comp_name <- res$player[selected_row]
    metrics_to_plot <- c("height_in", "wt", "ras", "forty_yard_dash", "vert", "broad")
    
    plot_player_radar(target_player = input$player_input, comp_player = comp_name, 
                      df = df_combined, position_filter = input$pos_input, metrics = metrics_to_plot)
  })
  
  # --- 2. OVERALL COMPS LOGIC ---
  
  overall_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    stat_w <- input$overall_stat_weight
    ath_w  <- 1 - stat_w
    
    tryCatch(
      get_overall_comps(
        target_player   = input$player_input, 
        df              = df_combined, 
        position_filter = input$pos_input,
        stat_weight     = stat_w,
        athletic_weight = ath_w
      ), 
      error = function(e) NULL
    )
  })
  
  output$overall_table <- renderDT({
    res <- overall_comps_react()
    validate(need(!is.null(res), "No overall comparison data available."))
    
    datatable(res, options = list(pageLength = 5, dom = 't', scrollX = TRUE), 
              selection = list(mode = 'single', selected = 1), rownames = FALSE) %>%
      formatRound(columns = c("overall_similarity", "stat_similarity", "athletic_similarity"), digits = 1)
  })
  
  output$overall_stat_radar <- renderPlotly({
    res <- overall_comps_react()
    validate(need(!is.null(res) && nrow(res) > 0, "Select a valid player to display radar chart."))
    
    selected_row <- input$overall_table_rows_selected
    if (is.null(selected_row) || selected_row > nrow(res)) selected_row <- 1
    
    comp_name <- res$player[selected_row]
    metrics_to_plot <- get_pos_metrics(input$pos_input, df_combined)
    
    plot_player_radar(target_player = input$player_input, comp_player = comp_name, 
                      df = df_combined, position_filter = input$pos_input, metrics = metrics_to_plot)
  })
  
  output$overall_ath_radar <- renderPlotly({
    res <- overall_comps_react()
    validate(need(!is.null(res) && nrow(res) > 0, "Select a valid player to display radar chart."))
    
    selected_row <- input$overall_table_rows_selected
    if (is.null(selected_row) || selected_row > nrow(res)) selected_row <- 1
    
    comp_name <- res$player[selected_row]
    metrics_to_plot <- c("height_in", "wt", "ras", "forty_yard_dash", "vert", "broad")
    
    plot_player_radar(target_player = input$player_input, comp_player = comp_name, 
                      df = df_combined, position_filter = input$pos_input, metrics = metrics_to_plot)
  })
  
  # --- 3. CUSTOM PROSPECT LOGIC ---
  
  observeEvent(input$go_to_custom, {
    updateTabsetPanel(session, "main_tabs", selected = "custom_tab")
  })
  
  output$custom_stat_inputs <- renderUI({
    req(input$custom_pos)
    metrics <- get_pos_metrics(input$custom_pos, df_combined) 
    fluidRow(
      lapply(metrics, function(m) {
        column(3, numericInput(inputId = paste0("custom_in_", m), label = m, value = 0, step = 0.1))
      })
    )
  })
  
  output$custom_ath_inputs <- renderUI({
    ath_metrics <- c("height_in", "wt", "ras", "forty_yard_dash", "vert", "broad", "three_cone", "shuttle")
    fluidRow(
      lapply(ath_metrics, function(m) {
        column(3, numericInput(inputId = paste0("custom_in_", m), label = m, value = 0, step = 0.1))
      })
    )
  })
  
  custom_df_react <- eventReactive(input$submit_custom, {
    req(input$custom_name, input$custom_pos)
    
    new_player <- tibble(
      player = input$custom_name,
      pos = input$custom_pos,
      draft_year = as.numeric(format(Sys.Date(), "%Y")),
      college_name = "Custom University"
    )
    
    stat_metrics <- get_pos_metrics(input$custom_pos, df_combined)
    ath_metrics <- c("height_in", "wt", "ras", "forty_yard_dash", "vert", "broad", "three_cone", "shuttle")
    
    for (m in c(stat_metrics, ath_metrics)) {
      val <- input[[paste0("custom_in_", m)]]
      new_player[[m]] <- ifelse(is.null(val), NA, val) 
    }
    
    bind_rows(df_combined, new_player)
  })
  
  output$custom_stat_table <- renderDT({
    temp_df <- custom_df_react()
    res <- get_stat_comps(input$custom_name, temp_df, input$custom_pos)
    datatable(res, options = list(pageLength = 5, dom = 't', scrollX = TRUE), 
              selection = list(mode = 'single', selected = 1), rownames = FALSE) %>%
      formatRound(columns = "stat_similarity", digits = 1)
  })
  
  output$custom_ath_table <- renderDT({
    temp_df <- custom_df_react()
    res <- get_athletic_comps(input$custom_name, temp_df, input$custom_pos)
    datatable(res, options = list(pageLength = 5, dom = 't', scrollX = TRUE), 
              selection = list(mode = 'single', selected = 1), rownames = FALSE) %>%
      formatRound(columns = "athletic_similarity", digits = 1)
  })
  
  output$custom_stat_radar <- renderPlotly({
    temp_df <- custom_df_react()
    res <- get_stat_comps(input$custom_name, temp_df, input$custom_pos)
    req(nrow(res) > 0)
    
    selected_row <- input$custom_stat_table_rows_selected
    if (is.null(selected_row) || selected_row > nrow(res)) selected_row <- 1
    
    comp_name <- res$player[selected_row]
    metrics_to_plot <- get_pos_metrics(input$custom_pos, temp_df)
    
    plot_player_radar(target_player = input$custom_name, comp_player = comp_name, 
                      df = temp_df, position_filter = input$custom_pos, metrics = metrics_to_plot)
  })
  
  output$custom_ath_radar <- renderPlotly({
    temp_df <- custom_df_react()
    res <- get_athletic_comps(input$custom_name, temp_df, input$custom_pos)
    req(nrow(res) > 0)
    
    selected_row <- input$custom_ath_table_rows_selected
    if (is.null(selected_row) || selected_row > nrow(res)) selected_row <- 1
    
    comp_name <- res$player[selected_row]
    metrics_to_plot <- c("height_in", "wt", "ras", "forty_yard_dash", "vert", "broad")
    
    plot_player_radar(target_player = input$custom_name, comp_player = comp_name, 
                      df = temp_df, position_filter = input$custom_pos, metrics = metrics_to_plot)
  })
}

# Run the Application 
shinyApp(ui = ui, server = server)
