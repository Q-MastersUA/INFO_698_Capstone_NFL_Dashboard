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

view(combined_df)

colnames(DT_Data)
##-----------
# UI test Number 2
##-----------

get_pos_stat_metrics <- function(pos_group, df) {
  
  # Customize list of each positions unique columns
  pos_map <- list(
    "WR"  = c("receptions", "yards", "yards_per_reception", "yards_per_route_run", "drop_rate", "touchdowns", "avg_depth_of_target", "yards_after_catch"),
    "RB"  = c("yards_per_attempt", "yards_ac_attempt", "rushing_grade", "missed_tackles_forced_per_run", "ten_plus_yd-run", "elusiveness_rating", "fumbles" ),
    "DT"  = c("pass_rush_grade", "pass_rush_percentage", "win_percentage", "tps_pass_rush_percenage", "tps_win_percentage", "_run_defense_grade", "stop_percentage")
    )
  
  # Grab mapped metrics for the selected position
  selected_metrics <- pos_map[[pos_group]]
  if (!is.null(selected_metrics)) {
    valid_metrics <- intersect(selected_metrics, names(df))
    if (length(valid_metrics) >= 3) return(valid_metrics)
  }
  
  # Fallback: Automatically find numeric stat columns that have data (>25% non-NA) 
  # for the selected position, excluding ID and combine/athletic columns
  exclude_cols <- c(
    "player", "draft_year", "draft_year", "pick",
    "ht", "wt", "ras","forty_yard_dash", "twenty_yard_split", "ten_yard_split",
    "vert", "broad", "bench", "shuttle", 
    "three_cone","arm_length", "hand_size",
    "stat_similarity", "athletic_similarity"
  )
  
  pos_df <- df %>% filter(pos == pos_group)
  num_cols <- names(pos_df)[sapply(pos_df, is.numeric)]
  stat_cols <- setdiff(num_cols, exclude_cols)
  
  # Keep only columns where this position actually has recorded stats
  active_cols <- stat_cols[sapply(stat_cols, function(col) {
    mean(!is.na(pos_df[[col]])) > 0.25 && sd(pos_df[[col]], na.rm = TRUE) > 0
  })]
  
  return(head(active_cols, 6))
}

# =====================================================================
# Helper 2: Safe Athletic Metric Resolver
# =====================================================================
# Prevents the Athletic Radar Plot from crashing if column names vary
# slightly (e.g., "forty" vs "forty_yard_dash" or "weight" vs "wt").
get_valid_athletic_metrics <- function(pos_group, df) {
  candidate_cols <- c(
    "height_in", "height", "wt", "weight", "ras", "RAS",
    "forty_yard_dash", "forty", "x40_yard", 
    "vert", "vertical", "broad", "broad_jump", 
    "shuttle", "three_cone", "cone", "bench"
  )
  
  present_cols <- intersect(candidate_cols, names(df))
  pos_df <- df %>% filter(pos == pos_group)
  
  # Retain only columns that have non-NA values for this position
  valid_cols <- present_cols[sapply(present_cols, function(col) {
    sum(!is.na(pos_df[[col]])) > 2 && sd(pos_df[[col]], na.rm = TRUE) > 0
  })]
  
  return(valid_cols)
}

# =====================================================================
# Helper 3: Percentile-Normalized Overlapping Radar Plot
# =====================================================================
plot_player_radar <- function(target_player, comp_player, df, metrics) {
  
  # 1. Keep only metrics that exist in df and are numeric
  valid_metrics <- intersect(metrics, names(df))
  valid_metrics <- valid_metrics[sapply(df[valid_metrics], is.numeric)]
  
  validate(
    need(length(valid_metrics) >= 3, 
         "Not enough valid numeric metrics available for this position to build a radar chart.")
  )
  
  # 2. Convert raw values into within-position percentiles (0 - 100)
  # This guarantees all radar axes share the exact same [0, 100] scale so traces overlap properly.
  lower_is_better <- c(
    "drop_rate", "forty_yard_dash", "forty", "x40_yard", "ten_split",
    "three_cone", "cone", "shuttle", "interceptions", "sacks_allowed", 
    "pressures_allowed", "hurries_allowed", "completion_pct_allowed", 
    "yards_allowed", "passer_rating_allowed"
  )
  
  df_norm <- df
  for (m in valid_metrics) {
    col_vals <- df_norm[[m]]
    if (all(is.na(col_vals))) {
      df_norm[[paste0(m, "_pct")]] <- 50
    } else if (m %in% lower_is_better) {
      # Invert rank so faster times / lower drop rates equal closer to 100th percentile
      df_norm[[paste0(m, "_pct")]] <- round((1 - percent_rank(col_vals)) * 100, 1)
    } else {
      df_norm[[paste0(m, "_pct")]] <- round(percent_rank(col_vals) * 100, 1)
    }
  }
  
  # 3. Extract single rows for Target and Comp players
  target_row <- df_norm %>% filter(player == target_player) %>% slice(1)
  comp_row   <- df_norm %>% filter(player == comp_player) %>% slice(1)
  
  validate(
    need(nrow(target_row) > 0 && nrow(comp_row) > 0, "Player data not found for radar comparison.")
  )
  
  pct_cols <- paste0(valid_metrics, "_pct")
  
  target_pct <- as.numeric(target_row[, pct_cols])
  comp_pct   <- as.numeric(comp_row[, pct_cols])
  
  target_raw <- as.numeric(target_row[, valid_metrics])
  comp_raw   <- as.numeric(comp_row[, valid_metrics])
  
  # Replace any isolated NA values with 0 on the radar so the polygon still draws
  target_pct[is.na(target_pct)] <- 0
  comp_pct[is.na(comp_pct)]     <- 0
  
  # Clean display labels for axes
  clean_labels <- tools::toTitleCase(gsub("_", " ", valid_metrics))
  
  # 4. Close the polygon loop by repeating the first value at the end
  theta_closed      <- c(clean_labels, clean_labels[1])
  target_pct_closed <- c(target_pct, target_pct[1])
  comp_pct_closed   <- c(comp_pct, comp_pct[1])
  target_raw_closed <- c(target_raw, target_raw[1])
  comp_raw_closed   <- c(comp_raw, comp_raw[1])
  
  # 5. Build overlapping Plotly scatterpolar chart
  plot_ly(type = 'scatterpolar', mode = 'lines+markers') %>%
    add_trace(
      r = target_pct_closed,
      theta = theta_closed,
      name = target_player,
      fill = 'toself',
      fillcolor = 'rgba(31, 119, 180, 0.25)',
      line = list(color = 'rgba(31, 119, 180, 1)', width = 2.5),
      marker = list(color = 'rgba(31, 119, 180, 1)', size = 7),
      hoverinfo = "text",
      text = paste0(
        "<b>", target_player, "</b><br>",
        theta_closed, ": ", round(target_raw_closed, 2),
        " (", target_pct_closed, "th %ile)"
      )
    ) %>%
    add_trace(
      r = comp_pct_closed,
      theta = theta_closed,
      name = comp_player,
      fill = 'toself',
      fillcolor = 'rgba(255, 127, 14, 0.25)',
      line = list(color = 'rgba(255, 127, 14, 1)', width = 2.5, dash = 'dot'),
      marker = list(color = 'rgba(255, 127, 14, 1)', size = 7),
      hoverinfo = "text",
      text = paste0(
        "<b>", comp_player, "</b><br>",
        theta_closed, ": ", round(comp_raw_closed, 2),
        " (", comp_pct_closed, "th %ile)"
      )
    ) %>%
    layout(
      polar = list(
        radialaxis = list(
          visible = TRUE,
          range = c(0, 100),
          ticksuffix = "%",
          tickfont = list(size = 10)
        )
      ),
      legend = list(orientation = "h", x = 0.3, y = -0.1),
      margin = list(t = 30, b = 50, l = 60, r = 60)
    )
}

# =====================================================================
# UI Definition
# =====================================================================
ui_2 <- fluidPage(
  titlePanel("NFL Prospect Similarity & Comp Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Prospect Configuration"),
      selectInput("pos_input", "Select Position Group:", choices = all_positions, selected = "WR"),
      uiOutput("player_selector_ui"),
      hr(),
      helpText("Explore statistical and athletic comparison tables alongside interactive radar profile charts. Click any row in the table to compare against that specific player.")
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Statistical Comps", 
                 br(),
                 h4("Top 5 Comps by On-Field Production Statistics"),
                 DTOutput("stat_table"),
                 br(),
                 h4("Visual Profile Comparison (Position Percentiles)"),
                 plotlyOutput("stat_radar_plot", height = "450px")
        ),
        tabPanel("Athletic Testing Comps", 
                 br(),
                 h4("Top 5 Comps by Combine & Athletic Testing"),
                 DTOutput("athletic_table"),
                 br(),
                 h4("Visual Profile Comparison (Position Percentiles)"),
                 plotlyOutput("athletic_radar_plot", height = "450px")
        )
      )
    )
  )
)

# =====================================================================
# Server Logic
# =====================================================================
server_2 <- function(input, output, session) {
  
  # 1. Reactive Dataset Filtered Strictly by Selected Position
  pos_filtered_df <- reactive({
    req(input$pos_input)
    df_combined %>% filter(pos == input$pos_input)
  })
  
  # 2. Update Prospect Dropdown Based on Position
  output$player_selector_ui <- renderUI({
    filtered_players <- pos_filtered_df() %>% 
      distinct(player) %>% 
      pull(player) %>% 
      sort()
    
    selectInput(
      "player_input", 
      "Select Target Prospect:", 
      choices = filtered_players, 
      selected = if ("Zay Jones" %in% filtered_players) "Zay Jones" else filtered_players[1]
    )
  })
  
  # 3. Reactive Similarity Calculations (Using Position-Filtered Data)
  stat_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    # Guard: Wait until player_input actually belongs to the newly selected position
    req(input$player_input %in% pos_filtered_df()$player)
    
    res <- tryCatch(
      get_stat_comps(input$player_input, pos_filtered_df(), input$pos_input), 
      error = function(e) NULL
    )
    
    # Filter the returned table columns so only relevant position stats are shown
    if (!is.null(res) && nrow(res) > 0) {
      pos_metrics <- get_pos_stat_metrics(input$pos_input, pos_filtered_df())
      id_cols <- intersect(c("player", "pos", "school", "college", "year", "draft_year", "stat_similarity"), names(res))
      keep_cols <- unique(c(id_cols, intersect(pos_metrics, names(res))))
      
      # Also drop any remaining columns that are 100% NA for this position
      res <- res %>% 
        select(any_of(keep_cols)) %>% 
        select(where(~ !all(is.na(.))))
    }
    res
  })
  
  athletic_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    req(input$player_input %in% pos_filtered_df()$player)
    
    res <- tryCatch(
      get_athletic_comps(input$player_input, pos_filtered_df(), input$pos_input), 
      error = function(e) NULL
    )
    
    # Drop any columns that are 100% NA for the selected position
    if (!is.null(res) && nrow(res) > 0) {
      res <- res %>% select(where(~ !all(is.na(.))))
    }
    res
  })
  
  # 4. Render DataTables
  output$stat_table <- renderDT({
    res <- stat_comps_react()
    validate(need(!is.null(res) && nrow(res) > 0, "No statistical data available for this prospect."))
    
    dt <- datatable(
      res, 
      options = list(pageLength = 5, dom = 't', scrollX = TRUE), 
      selection = list(mode = 'single', selected = 1), # Pre-selects #1 comp
      rownames = FALSE
    )
    if ("stat_similarity" %in% names(res)) {
      dt <- dt %>% formatRound(columns = "stat_similarity", digits = 1)
    }
    dt
  })
  
  output$athletic_table <- renderDT({
    res <- athletic_comps_react()
    validate(need(!is.null(res) && nrow(res) > 0, "No athletic testing data available for this prospect."))
    
    dt <- datatable(
      res, 
      options = list(pageLength = 5, dom = 't', scrollX = TRUE), 
      selection = list(mode = 'single', selected = 1), # Pre-selects #1 comp
      rownames = FALSE
    )
    if ("athletic_similarity" %in% names(res)) {
      dt <- dt %>% formatRound(columns = "athletic_similarity", digits = 1)
    }
    dt
  })
  
  # 5. Render Statistical Radar Plot
  output$stat_radar_plot <- renderPlotly({
    res <- stat_comps_react()
    validate(need(!is.null(res) && nrow(res) > 0, "Select a valid player to display radar chart."))
    
    # Use user-clicked row from table, or default to row 1 (#1 Comp)
    selected_row <- if (!is.null(input$stat_table_rows_selected)) input$stat_table_rows_selected else 1
    comp_name <- res$player[selected_row]
    
    # Dynamically fetch metrics for the selected position (e.g., RB vs WR)
    metrics_to_plot <- get_pos_stat_metrics(input$pos_input, pos_filtered_df())
    
    plot_player_radar(
      target_player = input$player_input, 
      comp_player   = comp_name, 
      df            = pos_filtered_df(), 
      metrics       = metrics_to_plot
    )
  })
  
  # 6. Render Athletic Radar Plot
  output$athletic_radar_plot <- renderPlotly({
    res <- athletic_comps_react()
    validate(need(!is.null(res) && nrow(res) > 0, "Select a valid player to display radar chart."))
    
    # Use user-clicked row from table, or default to row 1 (#1 Comp)
    selected_row <- if (!is.null(input$athletic_table_rows_selected)) input$athletic_table_rows_selected else 1
    comp_name <- res$player[selected_row]
    
    # Dynamically validate athletic columns present in df_combined
    metrics_to_plot <- get_valid_athletic_metrics(input$pos_input, pos_filtered_df())
    
    plot_player_radar(
      target_player = input$player_input, 
      comp_player   = comp_name, 
      df            = pos_filtered_df(), 
      metrics       = metrics_to_plot
    )
  })
}

shinyApp(ui = ui_2, server = server_2)


#==============================
# Version 3
#======================



get_pos_metrics <- function(position_filter, df) {
  pos_map <- list(
    "WR" = c("receptions", "yards", "yards_per_reception", 
             "yards_per_route_run", "avg_depth_of_target", "drop_rate"),
    "RB" = c("yards_per_attempt", "rushing_grade", "yards_ac_attempt", 
             "missed_tackles_forced_per_run", "ten_plus_yd_runs", "elusiveness_rating"),
    "DT"  = c("pass_rush_grade", "pass_rush_percentage", "win_percentage", "tps_pass_rush_percenage", "tps_win_percentage", "_run_defense_grade", "stop_percentage") 
  )
  
  valid_metrics <- intersect(pos_map[[position_filter]], colnames(df))
  
  # Fallback: If exact names aren't found, grab any valid numeric stats
  if (length(valid_metrics) < 3) {
    pos_sub <- df %>% filter(pos == position_filter)
    combine_and_id_cols <- c(
      "draft_year", "draft0year", "draft_round", "draft_rd", "ht", "height_in", "wt", 
      "ras", "forty_yard_dash", "twenty_yard_split", "ten_yard_split", "vert", 
      "broad", "shuttle", "three_cone", "arm", "hand", "bench", "wingspan"
    )
    num_cols <- colnames(pos_sub)[sapply(pos_sub, is.numeric)]
    candidate_cols <- setdiff(num_cols, combine_and_id_cols)
    valid_metrics <- candidate_cols[sapply(candidate_cols, function(col) {
      sum(!is.na(pos_sub[[col]])) > 2
    })]
  }
  return(head(valid_metrics, 6)) # Keeps the radar chart clean by limiting to 6 stats
}

plot_player_radar <- function(target_player, comp_player, df, position_filter, metrics, metric_labels = NULL) {
  library(plotly)
  
  # Ensure height_in exists if requested
  if ("height_in" %in% metrics && !"height_in" %in% colnames(df) && "ht" %in% colnames(df)) {
    df <- df %>% mutate(height_in = parse_height_to_inches(ht))
  }
  
  # Filter to the selected position group first so min/max scaling is accurate
  pos_df <- df %>% 
    filter(pos == position_filter) %>% 
    distinct(player, .keep_all = TRUE)
  
  valid_metrics <- intersect(metrics, colnames(pos_df))
  if (length(valid_metrics) < 3) return(NULL)
  
  # Invert timed drills / drop_rate so the outside edge of the radar is always "better"
  inverted_cols <- c("forty_yard_dash", "twenty_yard_split", "ten_yard_split", "shuttle", "three_cone", "drop_rate")
  for (col in intersect(valid_metrics, inverted_cols)) {
    pos_df[[col]] <- -1 * pos_df[[col]]
  }
  
  # Normalize metrics from 0 to 1 across ALL players at that position
  norm_df <- pos_df %>% 
    select(player, all_of(valid_metrics)) %>% 
    mutate(across(-player, ~ {
      min_val <- min(., na.rm = TRUE)
      max_val <- max(., na.rm = TRUE)
      if (is.na(min_val) || min_val == max_val) return(rep(0.5, n()))
      (. - min_val) / (max_val - min_val)
    })) %>%
    mutate(across(-player, ~ replace_na(., 0.5)))
  
  # Now subset to the 2 compared players
  subset_df <- norm_df %>% filter(player %in% c(target_player, comp_player))
  if (nrow(subset_df) < 2) return(NULL)
  
  target_vals <- subset_df %>% filter(player == target_player) %>% select(-player) %>% as.numeric()
  comp_vals   <- subset_df %>% filter(player == comp_player) %>% select(-player) %>% as.numeric()
  
  categories <- if (!is.null(metric_labels)) metric_labels else valid_metrics
  
  plot_ly(type = 'scatterpolar', mode = 'lines+markers', fill = 'toself') %>%
    add_trace(
      r = c(target_vals, target_vals[1]), 
      theta = c(categories, categories[1]), 
      name = target_player,
      fillcolor = 'rgba(152, 245, 255, 0.35)',
      line = list(color = 'cadetblue3', width = 2),
      marker = list(color = 'cadetblue3')
    ) %>%
    add_trace(
      r = c(comp_vals, comp_vals[1]), 
      theta = c(categories, categories[1]), 
      name = comp_player,
      fillcolor = 'rgba(255, 250, 205, 0.45)',
      line = list(color = 'goldenrod', width = 2),
      marker = list(color = 'goldenrod')
    ) %>%
    layout(
      polar = list(radialaxis = list(visible = TRUE, range = c(0, 1))),
      showlegend = TRUE,
      margin = list(t = 30, b = 30)
    )
}
# =====================================================================
# UI Definition (Version 3)
# =====================================================================
ui_3 <- fluidPage(
  titlePanel("NFL Prospect Similarity & Comp Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Prospect Configuration"),
      # Dropdown with explicitly defined choices including DT
      selectInput("pos_input", "Select Position Group:", 
                  choices = c("Wide Receiver" = "WR", 
                              "Running Back" = "RB", 
                              "Defensive Tackle" = "DT"), 
                  selected = "WR"),
      uiOutput("player_selector_ui"),
      hr(),
      # Navigation button for the Custom Prospect tab
      actionButton("go_to_custom", "Enter Custom Prospect Data", icon = icon("plus"), width = "100%", class = "btn-info"),
      hr(),
      helpText("Explore statistical and athletic comparison tables alongside interactive radar profile charts.")
    ),
    
    mainPanel(
      width = 9,
      # Added 'id' to tabsetPanel to allow programmatic navigation via the sidebar button
      tabsetPanel(id = "main_tabs", 
                  
                  tabPanel("Statistical Comps", value = "stat_tab",
                           br(),
                           h4("Top 5 Comps by On-Field Production Statistics"),
                           DTOutput("stat_table"),
                           br(),
                           h4("Visual Profile Comparison (Target vs. #1 Comp)"),
                           plotlyOutput("stat_radar_plot")
                  ),
                  
                  tabPanel("Athletic Testing Comps", value = "ath_tab",
                           br(),
                           h4("Top 5 Comps by Combine & Athletic Testing"),
                           DTOutput("athletic_table"),
                           br(),
                           h4("Visual Profile Comparison (Target vs. #1 Comp)"),
                           plotlyOutput("athletic_radar_plot")
                  ),
                  
                  # New Custom Prospect Entry Tab
                  tabPanel("Custom Prospect Entry", value = "custom_tab",
                           br(),
                           h4("Create Custom Prospect Profile"),
                           fluidRow(
                             column(4, textInput("custom_name", "Player Name:", "Custom Prospect")),
                             column(4, selectInput("custom_pos", "Position:", 
                                                   choices = c("WR", "RB", "DT"), selected = "WR"))
                           ),
                           hr(),
                           h4("Enter Statistics"),
                           # Dynamically generates fields based on the chosen position
                           uiOutput("custom_stat_inputs"), 
                           hr(),
                           h4("Enter Athletic Testing"),
                           # Dynamically generates athletic fields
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
                             column(6, h5("Stat Profile (vs #1 Comp)"), plotlyOutput("custom_stat_radar")),
                             column(6, h5("Athletic Profile (vs #1 Comp)"), plotlyOutput("custom_ath_radar"))
                           )
                  )
      )
    )
  )
)

# =====================================================================
# Server Logic (Version 3)
# =====================================================================
server_3 <- function(input, output, session) {
  
  # --- 1. EXISTING PROSPECT LOGIC ---
  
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
  
  stat_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    tryCatch(get_stat_comps(input$player_input, df_combined, input$pos_input), error = function(e) NULL)
  })
  
  athletic_comps_react <- reactive({
    req(input$player_input, input$pos_input)
    tryCatch(get_athletic_comps(input$player_input, df_combined, input$pos_input), error = function(e) NULL)
  })
  
  # Added: selection = list(mode = 'single', selected = 1) to default to #1 comp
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
    
    # Dynamic link: Pulls the player name from the currently selected row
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
    
    # Dynamic link: Pulls the player name from the currently selected row
    selected_row <- input$athletic_table_rows_selected
    if (is.null(selected_row) || selected_row > nrow(res)) selected_row <- 1
    
    comp_name <- res$player[selected_row]
    metrics_to_plot <- c("height_in", "wt", "ras", "forty_yard_dash", "vert", "broad")
    
    plot_player_radar(target_player = input$player_input, comp_player = comp_name, 
                      df = df_combined, position_filter = input$pos_input, metrics = metrics_to_plot)
  })
  
  # --- 2. CUSTOM PROSPECT LOGIC ---
  
  observeEvent(input$go_to_custom, {
    updateTabsetPanel(session, "main_tabs", selected = "custom_tab")
  })
  
  output$custom_stat_inputs <- renderUI({
    req(input$custom_pos)
    metrics <- get_pos_metrics(input$custom_pos, df_combined) 
    
    lapply(metrics, function(m) {
      column(3, numericInput(inputId = paste0("custom_in_", m), label = m, value = 0, step = 0.1))
    })
  })
  
  output$custom_ath_inputs <- renderUI({
    ath_metrics <- c("height_in", "wt", "ras", "forty_yard_dash", "vert", "broad", "three_cone", "shuttle")
    lapply(ath_metrics, function(m) {
      column(3, numericInput(inputId = paste0("custom_in_", m), label = m, value = 0, step = 0.1))
    })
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
    
    for(m in c(stat_metrics, ath_metrics)) {
      val <- input[[paste0("custom_in_", m)]]
      new_player[[m]] <- ifelse(is.null(val), NA, val) 
    }
    
    bind_rows(df_combined, new_player)
  })
  
  # Added: selection = list(mode = 'single', selected = 1) for custom tables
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
    
    # Dynamic link for custom stat table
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
    
    # Dynamic link for custom athletic table
    selected_row <- input$custom_ath_table_rows_selected
    if (is.null(selected_row) || selected_row > nrow(res)) selected_row <- 1
    
    comp_name <- res$player[selected_row]
    metrics_to_plot <- c("height_in", "wt", "ras", "forty_yard_dash", "vert", "broad")
    
    plot_player_radar(target_player = input$custom_name, comp_player = comp_name, 
                      df = temp_df, position_filter = input$custom_pos, metrics = metrics_to_plot)
  })
}

# Run the Application 
shinyApp(ui = ui_3, server = server_3)

