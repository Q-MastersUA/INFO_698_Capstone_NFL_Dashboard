---
  title: "Script for testing Similarty between Prospects"
author: "Quenten Masters"
date: "`r Sys.Date()`"
output:
pdf_document: default
html_document: default
---

# Loading Libraries 
library(tidyverse)
library(dplyr)  
library(readr)


## Calculating the Historical Comps of Player using both their Statistical Profile and Athletic Profile
## Loading the CSVs for RunningBacks and Widerecievers
Final_WR_ALL_Years <- read_csv("Data/Cleaned_Data/Final_WR_ALL_Years.csv")
View(Final_WR_ALL_Years)

RBs_Final_CSV <- read_csv("Data/Cleaned_Data/RBs_Final_CSV.csv")
View(RBs_Final_CSV)

#Rearrranging the columnc of the WR dataset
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

## Combining the Data frames into one DF with missing values being NA

combined_df <- bind_rows(Final_WR_ALL_Years,RBs_Final_CSV)
view(combined_df)

write.csv(combined_df, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/INFO_698_Capstone_NFL_Dashboard/Data/Cleaned_Data/Combined_Data", row.names = FALSE)

## Building a function to find the top five player comps 







