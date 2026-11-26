# title: "Script for testing Similarity between Prospects"
# author: "Quenten Masters"
# date: "`r Sys.Date()`"


# Loading Libraries 
library(tidyverse)
library(dplyr)  
library(readr)

# Importing Combined CSV
df <- read_csv("Data/Cleaned_Data/Combined_Data.csv")
View(Combined_Data)

## Calculating the Historical Comps of Player using both their Statistical Profile and Athletic Profile

## Building a function to find the top five player comps 

## Helper Function 1: Converting the Height variable to inches
parse_height_to_inches <- function(ht_vec) {
  sapply(ht_vec, function(ht) {
    if (is.na(ht) || ht == "") return(NA_real_)
    ht_clean <- gsub('"', '', ht)
    parts <- strsplit(ht_clean, "'")[[1]]
    if (length(parts) < 2) return(NA_real_)
    
    feet <- as.numeric(parts[1])
    inch_str <- parts[2]
    
    # Map fraction unicode characters
    frac <- 0
    if (grepl("⅛", inch_str)) frac <- 0.125
    else if (grepl("¼", inch_str)) frac <- 0.25
    else if (grepl("⅜", inch_str)) frac <- 0.375
    else if (grepl("½", inch_str)) frac <- 0.5
    else if (grepl("⅝", inch_str)) frac <- 0.625
    else if (grepl("¾", inch_str)) frac <- 0.75
    else if (grepl("⅞", inch_str)) frac <- 0.875
    
    clean_inch <- gsub("[^0-9.]", "", inch_str)
    inch_num <- if (clean_inch == "") 0 else as.numeric(clean_inch)
    
    return(feet * 12 + inch_num + frac)
  }, USE.NAMES = FALSE)
}


# Helper Function 2: Min-Max Normalization & Euclidean Distance
calculate_similarity_matrix <- function(input_df, inverted_cols = c('forty_yard_dash', 'twenty_yard_split', 'three_cone', 'ten_yard_split',
                                                                   'shuttle', 'drop_rate', 'fumbles','turnover_worthy_play_percentage',
                                                                   'pressure_to_sack', 'time_to_throw')) {
  # 1. Invert lower-is-better metrics (e.g., 40-yard dash, shuttle times)
  for (col in intersect(colnames(input_df), inverted_cols)) {
    input_df[[col]] <- -1 * input_df[[col]]
  }
  
  # 2. Min-Max Normalization (0 to 1 scale across position group)
  normalized <- input_df %>% 
    mutate(across(everything(), ~ {
      min_val <- min(., na.rm = TRUE)
      max_val <- max(., na.rm = TRUE)
      if (is.na(min_val) || min_val == max_val) return(rep(0.5, n()))
      (. - min_val) / (max_val - min_val)
    })) %>% 
    # Impute missing combine/production metrics with position group median
    mutate(across(everything(), ~ replace_na(., median(., na.rm = TRUE))))
  
  # 3. Calculate Euclidean Distance matrix and convert to % Similarity
  dist_matrix <- as.matrix(dist(normalized, method = "euclidean"))
  similarity_matrix <- 100 / (1 + dist_matrix)
  
  return(similarity_matrix)
}

# Function 1: Top 5 Comps Using Player On-Field Production Statistics

get_stat_comps <- function(target_player, 
                           df, 
                           position_filter = "WR", 
                           stat_metrics = NULL, 
                           top_n = 5) {
  
  # 1. Filter by position group and clear duplicates
  pos_df <- df %>% 
    filter(pos == position_filter) %>% 
    distinct(player, .keep_all = TRUE)
  
  # 2. Partial/Case-insensitive name match
  matched_name <- pos_df %>% 
    filter(str_detect(str_to_lower(player), str_to_lower(target_player))) %>% 
    pull(player) %>% 
    first()
  
  if (is.null(matched_name) || is.na(matched_name)) {
    stop(paste("Player matching '", target_player, "' not found in position: ", position_filter))
  }
  
  # 3. Dynamically select stat columns unique to the position if none were manually passed
  if (is.null(stat_metrics)) {
    
    # Optional: Define exact preferred columns for specific positions
    pos_map <- list(
      "WR" = c("receptions", "yards", "yards_per_reception", 
               "yards_per_route_run", "avg_depth_of_target", "drop_rate"),
      "RB" = c("yards_per_attempt", "rushing_grade", "yards_ac_attempt", 
               "missed_tackles_forced_per_run", "ten_plus_yd_runs", "elusiveness_rating"),
      "DT" = c("pass_rush_grade", "pass_rush_percentage", "win_percentage", 
               "tps_pass_rush_percenage", "tps_win_percentage", "_run_defense_grade", "stop_percentage")
    )
    
    if (position_filter %in% names(pos_map)) {
      stat_metrics <- pos_map[[position_filter]]
    } else {
      # Automatic fallback for any other position (DE, QB, TE, etc.):
      # Grab all numeric columns that aren't ID/combine metrics and have non-NA data for this position
      exclude_cols <- c(
        "draft_year", "draft0year", "draft_round", "draft_rd", "pick", "age",
        "ht", "height_in", "wt", "ras", "forty_yard_dash", "twenty_yard_split", 
        "ten_yard_split", "vert", "broad", "shuttle", "three_cone", "bench", "arm", "hand"
      )
      
      num_cols <- colnames(pos_df)[sapply(pos_df, is.numeric)]
      candidate_cols <- setdiff(num_cols, exclude_cols)
      
      # Keep only columns where at least 25% of players at this position have data
      stat_metrics <- candidate_cols[sapply(candidate_cols, function(col) {
        mean(!is.na(pos_df[[col]])) > 0.25
      })]
    }
  }
  
  # Select statistical columns that exist in the dataset
  valid_metrics <- intersect(stat_metrics, colnames(pos_df))
  
  if (length(valid_metrics) == 0) {
    stop(paste("No valid statistical columns found for position:", position_filter))
  }
  
  metric_df <- pos_df %>% select(all_of(valid_metrics))
  
  # 4. Compute similarity matrix
  similarity_matrix <- calculate_similarity_matrix(metric_df)
  target_idx <- which(pos_df$player == matched_name)
  
  # 5. Return top N comps with only that position's unique stat columns
  top_comps <- pos_df %>% 
    mutate(stat_similarity = round(similarity_matrix[target_idx, ], 1)) %>% 
    filter(player != matched_name) %>% 
    arrange(desc(stat_similarity)) %>% 
    slice(1:top_n) %>% 
    select(player, draft_year, pos, college_name, stat_similarity, all_of(valid_metrics))
  
  return(top_comps)
}

# =====================================================================
# Function 2: Top 5 Comps Using Athletic & Combine Testing Metrics
# =====================================================================
get_athletic_comps <- function(target_player, 
                               df, 
                               position_filter = "WR", 
                               athletic_metrics = c("height_in", "wt", "ras", "forty_yard_dash", 
                                                    "ten_yard_split", "vert", "broad", "shuttle", "three_cone"), 
                               top_n = 5) {
  
  # Preprocess height to inches if needed
  if ("ht" %in% colnames(df) && !"height_in" %in% colnames(df)) {
    df <- df %>% mutate(height_in = parse_height_to_inches(ht))
  }
  
  # Filter by position group and clear duplicates
  pos_df <- df %>% 
    filter(pos == position_filter) %>% 
    distinct(player, .keep_all = TRUE)
  
  # Partial/Case-insensitive name match
  matched_name <- pos_df %>% 
    filter(str_detect(str_to_lower(player), str_to_lower(target_player))) %>% 
    pull(player) %>% 
    first()
  
  if (is.null(matched_name) || is.na(matched_name)) {
    stop(paste("Player matching '", target_player, "' not found in position: ", position_filter))
  }
  
  # Select athletic metrics and flag timed drills (lower is better)
  valid_metrics <- intersect(athletic_metrics, colnames(pos_df))
  metric_df <- pos_df %>% select(all_of(valid_metrics))
  
  timed_drills <- c("forty_yard_dash", "twenty_yard_split", "ten_yard_split", "shuttle", "three_cone")
  
  # Compute similarity matrix with inverted timed drills
  similarity_matrix <- calculate_similarity_matrix(metric_df, inverted_cols = timed_drills)
  target_idx <- which(pos_df$player == matched_name)
  
  # Return top N comps
  top_comps <- pos_df %>% 
    mutate(athletic_similarity = round(similarity_matrix[target_idx, ], 1)) %>% 
    filter(player != matched_name) %>% 
    arrange(desc(athletic_similarity)) %>% 
    slice(1:top_n) %>% 
    select(player, draft_year, pos, college_name, athletic_similarity, all_of(valid_metrics))
  
  return(top_comps)
}

# =====================================================================
# Function 3: Top 5 Overall Comps (Weighted Stat + Athletic Similarity)
# =====================================================================
get_overall_comps <- function(target_player, 
                              df, 
                              position_filter = "WR", 
                              stat_metrics = NULL,
                              athletic_metrics = c("height_in", "wt", "ras", "forty_yard_dash", 
                                                   "ten_yard_split", "vert", "broad", "shuttle", "three_cone"),
                              stat_weight = 0.5, 
                              athletic_weight = 0.5, 
                              top_n = 5) {
  
  # 1. Ensure weights sum to 1 (normalizes automatically if someone enters 60 and 40)
  total_weight <- stat_weight + athletic_weight
  stat_weight <- stat_weight / total_weight
  athletic_weight <- athletic_weight / total_weight
  
  # 2. Preprocess height to inches if needed
  if ("ht" %in% colnames(df) && !"height_in" %in% colnames(df)) {
    df <- df %>% mutate(height_in = parse_height_to_inches(ht))
  }
  
  # 3. Filter by position group and clear duplicates
  pos_df <- df %>% 
    filter(pos == position_filter) %>% 
    distinct(player, .keep_all = TRUE)
  
  # 4. Partial/Case-insensitive name match
  matched_name <- pos_df %>% 
    filter(str_detect(str_to_lower(player), str_to_lower(target_player))) %>% 
    pull(player) %>% 
    first()
  
  if (is.null(matched_name) || is.na(matched_name)) {
    stop(paste("Player matching '", target_player, "' not found in position: ", position_filter))
  }
  
  target_idx <- which(pos_df$player == matched_name)
  
  # 5. Compute Statistical Similarity Matrix
  if (is.null(stat_metrics)) {
    stat_metrics <- get_pos_metrics(position_filter, pos_df)
  }
  valid_stat_metrics <- intersect(stat_metrics, colnames(pos_df))
  stat_matrix <- calculate_similarity_matrix(pos_df %>% select(all_of(valid_stat_metrics)))
  
  # 6. Compute Athletic Similarity Matrix
  valid_ath_metrics <- intersect(athletic_metrics, colnames(pos_df))
  timed_drills <- c("forty_yard_dash", "twenty_yard_split", "ten_yard_split", "shuttle", "three_cone")
  ath_matrix <- calculate_similarity_matrix(pos_df %>% select(all_of(valid_ath_metrics)), 
                                            inverted_cols = timed_drills)
  
  # 7. Combine scores using the weighted average
  stat_scores <- stat_matrix[target_idx, ]
  ath_scores  <- ath_matrix[target_idx, ]
  overall_scores <- (stat_weight * stat_scores) + (athletic_weight * ath_scores)
  
  # 8. Return top N overall comps with the breakdown
  top_comps <- pos_df %>% 
    mutate(
      overall_similarity  = round(overall_scores, 1),
      stat_similarity     = round(stat_scores, 1),
      athletic_similarity = round(ath_scores, 1)
    ) %>% 
    filter(player != matched_name) %>% 
    arrange(desc(overall_similarity)) %>% 
    slice(1:top_n) %>% 
    select(player, draft_year, pos, college_name, 
           overall_similarity, stat_similarity, athletic_similarity)
  
  return(top_comps)
}

##Testing Functions
stat_test <- get_stat_comps(
  target_player = "Abdul Carter", 
  df = df, 
  position_filter = "DE"
)

cat("\n=== Statistical Comps Results ===\n")
print(stat_test)

athletic_test <- get_athletic_comps(
  target_player = "Abdul Carter", 
  df = df, 
  position_filter = "DE"
)

cat("\n=== Athletic Comps Results ===\n")
print(athletic_test)

overall_test <- get_overall_comps(
  target_player = "Abdul Carter",
  df = df, 
  position_filter = "DE"
)


#---------------------
#Function to generate the Spider Charts in plotly for the Dash Board
# --------------------

plot_player_radar <- function(target_player, comp_player, df, metrics, metric_labels = NULL) {
  
  # 1. Keep only metrics that actually exist in df
  valid_metrics <- intersect(metrics, colnames(df))
  if (length(valid_metrics) < 3) return(NULL)
  
  # Deduplicate players across the full position dataframe
  pos_df <- df %>% distinct(player, .keep_all = TRUE)
  
  # Save raw values for interactive hover tooltips
  raw_subset <- pos_df %>%
    filter(player %in% c(target_player, comp_player)) %>%
    select(player, all_of(valid_metrics))
  
  if (nrow(raw_subset) < 2) return(NULL)
  
  # 2. Invert lower-is-better metrics so outer edge = better
  inverted_cols <- c("forty_yard_dash", "twenty_yard_split", "ten_yard_split", 
                     "shuttle", "three_cone", "drop_rate")
  for (col in intersect(valid_metrics, inverted_cols)) {
    pos_df[[col]] <- -1 * pos_df[[col]]
  }
  
  # 3. Normalize 0 to 1 across the ENTIRE position group first
  norm_df <- pos_df %>% 
    select(player, all_of(valid_metrics)) %>% 
    mutate(across(-player, ~ {
      min_val <- min(., na.rm = TRUE)
      max_val <- max(., na.rm = TRUE)
      if (is.na(min_val) || min_val == max_val) return(rep(0.5, n()))
      (. - min_val) / (max_val - min_val)
    })) %>%
    # Impute NAs so the radar polygon doesn't break
    mutate(across(-player, ~ replace_na(., 0.5)))
  
  # 4. Now subset to the 2 compared players
  target_vals <- norm_df %>% filter(player == target_player) %>% select(-player) %>% as.numeric()
  comp_vals   <- norm_df %>% filter(player == comp_player)   %>% select(-player) %>% as.numeric()
  
  target_raw <- raw_subset %>% filter(player == target_player) %>% select(-player) %>% as.numeric()
  comp_raw   <- raw_subset %>% filter(player == comp_player)   %>% select(-player) %>% as.numeric()
  
  categories <- if (!is.null(metric_labels)) metric_labels else valid_metrics
  
  # Close the polygon loop
  theta_closed <- c(categories, categories[1])
  
  # 5. Build interactive overlapping Plotly radar chart
  fig <- plot_ly(type = 'scatterpolar', mode = 'lines+markers', fill = 'toself') %>%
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
  
  return(fig)
}












