# title: "Script for testing Similarty between Prospects"
# author: "Quenten Masters"
# date: "`r Sys.Date()`"


# Loading Libraries 
library(tidyverse)
library(dplyr)  
library(readr)


## Calculating the Historical Comps of Player using both their Statistical Profile and Athletic Profile
## Loading the CSVs for RunningBacks and Widerecievers and DTS
Final_WR_ALL_Years <- read_csv("Data/Cleaned_Data/Final_WR_ALL_Years.csv")
View(Final_WR_ALL_Years)

RBs_Final_CSV <- read_csv("Data/Cleaned_Data/RBs_Final_CSV.csv")
View(RBs_Final_CSV)

DT_Data <- read_csv("Data/Cleaned_Data/DT_Data.csv")
View(DT_Data)

#Rearranging the columns of the WR data set
Final_WR_ALL_Years <- Final_WR_ALL_Years %>% 
  relocate(player, draft0year, position, college_name, ht, wt)

# Renaming Column names to match across data sets.
RBs_Final_CSV <- RBs_Final_CSV %>%
  rename(
    pos = postion,
    yards_per_attempt = ypa,
    rushing_grade = rugrg,
    yards_ac_attempt = ycoa,
    missed_tackles_forced_per_run = mtf_per_run,
    ten_plus_yd_runs = plus10,
    elusiveness_rating = elu_rtg,
    yards_per_route_run = y_rr,
    forty_yard_dash = X40_yard,
    twenty_yard_split = X20_yard,
    ten_yard_split = X10_split,
    three_cone = X3cone,
    draft_round = draft_rd
    
  )

# Renaming Wide Reciever Columns and reorganizing them
Final_WR_ALL_Years <- Final_WR_ALL_Years %>%
  rename(
    draft_year = draft0year,
    pos = position,
    yards_per_route_run = yprr,
    forty_yard_dash = `40_dash`,
    twenty_yard_split = `20_split`,
    ten_yard_split = `10_split`,
  )

Final_WR_ALL_Years <- Final_WR_ALL_Years %>%
  rename(
    three_cone = `3_cone`
  )

## Combining the Data frames into one DF with missing values being NA Adding DT to the final CSV

combined_df <- bind_rows(Final_WR_ALL_Years,RBs_Final_CSV, DT_Data)
view(combined_df)

## Cleaning the data frame to replace collegenames with NA values

combined_df <- combined_df %>%
  # First, drop the completely empty NA rows at the bottom of your CSV
  filter(!is.na(player)) %>% 
  mutate(college_name = case_match(
    player,
    "DaeSean Hamilton"      ~ "Penn State",
    "KeeSean Johnson"       ~ "Fresno State",
    "Olabisi Johnson"       ~ "Colorado State",
    "Mecole Hardman Jr."    ~ "Georgia",
    "Terry McLaurin"        ~ "Ohio State",
    "D.K. Metcalf"          ~ "Mississippi",
    "Terry Godwin II"       ~ "Georgia",
    "James Proche II"       ~ "Southern Methodist",
    "Gabe Davis"            ~ "Central Florida",
    "KJ Hamler"             ~ "Penn State",
    "CeeDee Lamb"           ~ "Oklahoma",
    "Henry Ruggs III"       ~ "Alabama",
    "Dez Fitzpatrick"       ~ "Louisville",
    "Terrace Marshall Jr."  ~ "Louisiana State",
    "Joshua Palmer"         ~ "Tennessee",
    "Demetric Felton Jr."   ~ "UCLA",
    "Racey McMath"          ~ "Louisiana State",
    "Calvin Austin III"     ~ "Memphis",
    "John Metchie III"      ~ "Alabama",
    "Michael Woods II"      ~ "Oklahoma",
    "Tank Dell"             ~ "Houston",
    "Charlie Jones"         ~ "Purdue",
    "Luke McCaffrey"        ~ "Rice",
    "Jalen McMillan"        ~ "Washington",
    "Ladd McConkey"         ~ "Georgia",
    "Tetairoa McMillan"     ~ "Arizona",
    "LaJohntay Wester"      ~ "Colorado",
    "Luther Burden III"     ~ "Missouri",
    "KeAndre Lambert-Smith" ~ "Auburn",
    "Jimmy Horn Jr."        ~ "Colorado",
    "Dont'e Thornton Jr."   ~ "Tennessee",
    "Isaac TeSlaa"          ~ "Arkansas",
    "KC Concepcion"         ~ "Texas A&M",
    "CJ Williams"           ~ "Stanford",
    "Chris Brazzell II"     ~ "Tennessee",
    "CJ Daniels"            ~ "Miami",
    .default = college_name # Keeps all existing college names intact
  ))

combined_df %>% filter(is.na(college_name)) %>% select(player, draft_year, college_name)


## Cleaning DT pos column

DT_Data <- DT_Data %>% mutate(pos = "DT")
view(DT_Data)
write.csv(DT_Data, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/INFO_698_Capstone_NFL_Dashboard/Data/Cleaned_Data/DT_Data.csv", row.names = FALSE)

### Resubmit if anything changes above
write.csv(combined_df, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/INFO_698_Capstone_NFL_Dashboard/Data/Cleaned_Data/Combined_Data.csv", row.names = FALSE)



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
calculate_similarity_matrix <- function(input_df, inverted_cols = c('forty_yard_dash', 'twenty_yard-split', 'three_cone', 'ten_yard_split',
                                                                   'shuttle', 'drop_rate')) {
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
                           stat_metrics = c("receptions", "yards", "yards_per_reception", 
                                            "yards_per_route_run", "avg_depth_of_target", "drop_rate"), 
                           top_n = 5) {
  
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
  
  # Select statistical columns existing in dataset
  valid_metrics <- intersect(stat_metrics, colnames(pos_df))
  metric_df <- pos_df %>% select(all_of(valid_metrics))
  
  # Compute similarity matrix
  similarity_matrix <- calculate_similarity_matrix(metric_df)
  target_idx <- which(pos_df$player == matched_name)
  
  # Return top N comps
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

##Testing Functions
stat_test <- get_stat_comps(
  target_player = "Zay Jones", 
  df = combined_df, 
  position_filter = "WR"
)

cat("\n=== Statistical Comps Results ===\n")
print(stat_test)

athletic_test <- get_athletic_comps(
  target_player = "Jonah Coleman", 
  df = combined_df, 
  position_filter = "RB"
)

cat("\n=== Athletic Comps Results ===\n")
print(athletic_test)


#---------------------
#Function to generate the Spider Charts in plotly for the Dash Board
# --------------------

plot_player_radar <- function(target_player, comp_player, df, metrics, metric_labels = NULL) {
  library(plotly)
  
  # Extract target and comp data
  subset_df <- df %>% 
    filter(player %in% c(target_player, comp_player)) %>% 
    distinct(player, .keep_all = TRUE)
  
  if (nrow(subset_df) < 2) return(NULL)
  
  # Normalize metrics from 0 to 1 across the position for fair visual scaling
  norm_df <- subset_df %>% 
    select(player, all_of(metrics)) %>% 
    mutate(across(-player, ~ {
      min_val <- min(., na.rm = TRUE)
      max_val <- max(., na.rm = TRUE)
      if (is.na(min_val) || min_val == max_val) return(rep(0.5, n()))
      (. - min_val) / (max_val - min_val)
    }))
  
  # Reshape for plotly polar coordinates
  target_vals <- norm_df %>% filter(player == target_player) %>% select(-player) %>% as.numeric()
  comp_vals   <- norm_df %>% filter(player == comp_player) %>% select(-player) %>% as.numeric()
  
  categories <- if(!is.null(metric_labels)) metric_labels else metrics
  
  # Build Plotly Spider/Radar chart
  fig <- plot_ly(type = 'scatterpolar', fill = 'toself') %>%
    add_trace(r = c(target_vals, target_vals[1]), theta = c(categories, categories[1]), name = target_player, marker = list(color = 'cadetblue1')) %>%
    add_trace(r = c(comp_vals, comp_vals[1]), theta = c(categories, categories[1]), name = comp_player, marker = list(color = 'lemonchiffon')) %>%
    layout(
      polar = list(radialaxis = list(visible = TRUE, range = c(0, 1))),
      showlegend = TRUE,
      margin = list(t = 20, b = 20)
    )
  
  return(fig)
}












