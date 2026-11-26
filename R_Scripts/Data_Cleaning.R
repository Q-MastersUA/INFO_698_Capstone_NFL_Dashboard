###
title: "Initial Data Cleaning Capstone Project"
author: "Quenten Masters"
date: "`r Sys.Date()`"
output:
  pdf_document: default
html_document: default
###
  
# Loading Libraries
library(tidyverse)
library(gapminder)
library(dplyr)
library(readr)
#Set Working Directory
setwd("C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/INFO_698_Capstone_NFL_Dashboard/R_Scripts")
getwd()  #It is set correctly

#Importing Data for WRs
## 2017 Draft Class
Draft_2017_Recieving_Summary <- read_csv("INFO_698_CSVs/2017_Draft_Recieving_Summary.csv")
Columns_2017_WR_Draft <- Draft_2017_Recieving_Summary[,c("player","position","avg_depth_of_target","drop_rate","drops","receptions","yards"
                                                          ,"yards_after_catch","yards_after_catch_per_reception","yards_per_reception"
                                                          ,"yprr")]
# Taking a Copied List of Drafted Wr and Making a Vector
#WR_Drafted_2017 <- readClipboard()

#Modifying names to match capitalization
  #WR_Drafted_2017[2] <- "ArDarius Stewart"
  #WR_Drafted_2017[11] <- "DeAngelo Yancey"
  #WR_Drafted_2017[14] <- "Isaiah McKenzie"
  #WR_Drafted_2017[19] <- "JuJu Smith-Schuster"

# 2. Save it to your working directory as a CSV
# write.csv(WR_Drafted_2017, "WR_Drafted_2017.csv", row.names = FALSE)

# 3. How to read it back into R in the future:
WR_Drafted_2017 <- read_csv("Data/WR_Drafted_2017.csv")
names_2017 <- WR_Drafted_2017$x

# 4. Filter the data frame 
Filtered_2017_WR_Draft <- Columns_2017_WR_Draft %>% 
  filter(player %in% names_2017)

# 5. Adding Table for athletic Scores for each player
Athletic_Scores_2017_WR <- read_csv("INFO_698_CSVs/NFL_Prospects_Stats_All Postions.csv")
Athletic_Scores_2017_WR <- Athletic_Scores_2017_WR %>%
  mutate(player = case_match(player,
                            "Ardarius Stewart"  ~ "ArDarius Stewart",
                            "Deangelo Yancey"     ~ "DeAngelo Yancey",
                            "Isaiah Mckenzie" ~ "Isaiah McKenzie",
                            "Juju Smith0Schuster"   ~  "JuJu Smith-Schuster",
                             .default = player # Keeps everything else exactly as it was
  ))


# 6. Combining the tables into one Data frame for 2017 WR
Final_2017_WR <- Filtered_2017_WR_Draft %>%
  left_join(Athletic_Scores_2017_WR, by = "player")

## write.csv(Final_2017_WR, "Final_WR_2017.csv", row.names = FALSE) ## Completed


### 2018 Draft Class ####
Draft_2018_Recieving_Summary <- read_csv("INFO_698_CSVs/2018_Draft_Recieving_summary.csv")
Columns_2018_WR_Draft <- Draft_2017_Recieving_Summary[,c("player","position","avg_depth_of_target","drop_rate","drops","receptions","yards"
                                                         ,"yards_after_catch","yards_after_catch_per_reception","yards_per_reception"
                                                         ,"yprr")]
Columns_2018_WR_Draft <- Columns_2018_WR_Draft %>% add_row(player = "Marcell Ateman",position = "WR",avg_depth_of_target = 15.3,drop_rate=5.2,
                                                           drops = 3, receptions = 55, yards = 1053, yards_after_catch = 315, 
                                                           yards_after_catch_per_reception = 5.7,yards_per_reception = 19.1, yprr = 3.42
                                                           )
Columns_2018_WR_Draft <- Columns_2018_WR_Draft %>% add_row(player = "Trey Quinn",position = "WR",avg_depth_of_target = 8.6,drop_rate=1.9,
                                                           drops = 2, receptions = 106, yards = 1191, yards_after_catch = 512, 
                                                           yards_after_catch_per_reception = 4.8,yards_per_reception = 11.2, yprr = 2.73
)

# Taking a Copied List of Drafted Wr and Making a Vector
### WR_Drafted_2018 <- readClipboard()


# 2. Save it to your working directory as a CSV
write.csv(WR_Drafted_2018, "WR_Drafted_2018.csv", row.names = FALSE)

# 3. How to read it back into R in the future:
WR_Drafted_2018 <- read_csv("Data/WR_Drafted_2018.csv")
names_2018 <- WR_Drafted_2018$x

#Modifying Names to Match
WR_Drafted_2018 <- WR_Drafted_2018 %>%
  mutate(x = case_match(x,
                             "D.J. Moore" ~ "DJ Moore",
                             "DJ Chark" ~ "DJ Chark Jr.",
                             "Ray-Ray McCloud" ~ "Ray-Ray McCloud III",
                             .default = x # Keeps everything else exactly as it was
  ))
names_2018 <- WR_Drafted_2018$x

# 4. Filter the data frame 
Filtered_2018_WR_Draft <- Columns_2018_WR_Draft %>% 
  filter(player %in% names_2018)


# 5. Adding Table for athletic Scores for each player
RAS_2018_Draft_Class <- read_csv("INFO_698_CSVs/RAS_2018_Draft_Class.csv")
RAS_2018_Draft_Class <- RAS_2018_Draft_Class %>%
  drop_na()
RAS_2018_Draft_Class <- RAS_2018_Draft_Class[-24,]


# 6. Combining the tables into one Data frame for 2018 WR
Final_2018_WR <- Filtered_2018_WR_Draft %>%
  left_join(RAS_2018_Draft_Class, by = "player")


# Saving Final CSV for 2018
 ### write.csv(Final_2018_WR, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/
     ### Capstone_Code/Data/Final_Data_By_Year/Final_WR_2018.csv", row.names = FALSE) ## Completed


### 2019 - 2026 Draft Class ####
Draft_2019_Recieving_Summary <- read_csv("INFO_698_CSVs/2019_Draft_Recieving_summary.csv")
Draft_2019_Recieving_Summary$draft0year <- 2019


Draft_2020_Recieving_Summary <- read_csv("INFO_698_CSVs/2020_Draft_Recieving_summary.csv")
Draft_2020_Recieving_Summary$draft0year <- 2020


Draft_2021_Recieving_Summary <- read_csv("INFO_698_CSVs/2021_Draft_Recieving_summary.csv")
Draft_2021_Recieving_Summary$draft0year <- 2021

Draft_2022_Recieving_Summary <- read_csv("INFO_698_CSVs/2022_Draft_Recieving_summary.csv")
Draft_2022_Recieving_Summary$draft0year <- 2022

Draft_2023_Recieving_Summary <- read_csv("INFO_698_CSVs/2023_Draft_Recieving_summary.csv")
Draft_2023_Recieving_Summary$draft0year <- 2023

Draft_2024_Recieving_Summary <- read_csv("INFO_698_CSVs/2024_Draft_Recieving_summary.csv")
Draft_2024_Recieving_Summary$draft0year <- 2024

Draft_2025_Recieving_Summary <- read_csv("INFO_698_CSVs/2025_Draft_Recieving_summary.csv")
Draft_2025_Recieving_Summary$draft0year <- 2025

Draft_2026_Recieving_Summary <- read_csv("INFO_698_CSVs/2026_Draft_Recieving_summary.csv")
Draft_2026_Recieving_Summary$draft0year <- 2026

## Combine into A Single Sheet
Draft_List <- list(Draft_2019_Recieving_Summary,Draft_2020_Recieving_Summary, Draft_2021_Recieving_Summary, Draft_2022_Recieving_Summary,
                   Draft_2023_Recieving_Summary,Draft_2024_Recieving_Summary,Draft_2025_Recieving_Summary,Draft_2026_Recieving_Summary)

Draft_19_26_Combined <- bind_rows(Draft_List)


Filtered_19_26_Combined <- Draft_19_26_Combined[,c("player","position","avg_depth_of_target","drop_rate","drops","receptions","yards"
                                                         ,"yards_after_catch","yards_after_catch_per_reception","yards_per_reception"
                                                         ,"yprr","draft0year")]
## Completed
# write.csv(Filtered_19_26_Combined,"C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/Capstone_Code/Data/2019_2026_WR_Class.csv", row.names = FALSE)
WR_2019_2026_All <- read.csv("Data/2019_2026_WR_Class.csv")

# Cleaning data to make sure Names and Years Match
WR_2019_2026_All[3302, "draft0year"] <- "2021" #Ja"Marr Chase
WR_2019_2026_All[3477, "draft0year"] <- "2021" # Nico Collins

WR_2019_2026_All <- WR_2019_2026_All %>% add_row(player = "Puka Nacua",position = "WR",avg_depth_of_target = 12,drop_rate=5.9,
                                                           drops = 3, receptions = 48, yards = 625, yards_after_catch = 356, 
                                                           yards_after_catch_per_reception = 7.4,yards_per_reception = 13, yprr = 3.53
)
WR_2019_2026_All[34294, "draft0year"] <- "2023" # Puka Nucau


# Taking a Copied List of Drafted Wr and Making a Vector
# WR_Drafted_19_26 <- readClipboard()


# 2. Save it to your working directory as a CSV
write.csv(WR_Drafted_19_26, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/Capstone_Code/Data/WR_Drafted_2019_2026.csv", row.names = FALSE)

# 3. How to read it back into R in the future:
WR_Drafted_19_26 <- read_csv("Data/WR_Drafted_2019_2026.csv")
WR_Drafted_19_26 <- WR_Drafted_19_26 %>%
  extract(
    col = x,          # The column you want to split
    into = c("player", "draft0year"), # The names of your two new columns
    regex = "(.*)\\s(\\S+)$"
  )

#Modifying Names to Match


# 4. Filter the data frame 
WR_2019_2026_All_Filtered <- WR_2019_2026_All %>% 
  # Convert the year to a number in case it's the character one
  mutate(draft0year = as.numeric(draft0year)) %>% 
  semi_join(
    WR_Drafted_19_26 %>% mutate(draft0year = as.numeric(draft0year)), 
    by = c("draft0year", "player")
  )


# 5. Adding Table for athletic Scores for each player
WR_2019_2026_RAS <- read_csv("Data/Draft_Classess/WR_2019_2026_RAS.csv")
WR_2019_2026_RAS <- WR_2019_2026_RAS %>%
  drop_na()



# 6. Combining the tables into one Data frame for 2018 WR
Final_2019_2026 <- WR_2019_2026_All_Filtered %>%
  left_join(WR_2019_2026_RAS, by = "player")

Final_2019_2026 <- Final_2019_2026 %>% select(-draft0year.y)
Final_2019_2026 <- Final_2019_2026 %>% rename(draft0year = draft0year.x)


# Saving Final CSV for 2018
## write.csv(Final_2019_2026, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/Capstone_Code/Data/Final_Data_By_Year/Final_2019_2026.csv", row.names = FALSE) ## Completed

Final_List <- list(Final_2017_WR,Final_2018_WR,Final_2019_2026)

Final_WR_ALL_Years <- bind_rows(Final_List)


## Final WR DATA FOR Future Use
Final_WR_ALL_Years <- read_csv("Data/Cleaned_Data/Final_WR_ALL_Years.csv")
View(Final_WR_ALL_Years)

### Running back CSV Cleaning

RBs_Final_CSV <- read.csv("C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/Capstone_Code/Data/RB_2026_2017.csv")

## Renaming Columns to match the naming systems in use
RBs_Final_CSV <- RBs_Final_CSV %>% rename(
    ypa = YPA,
    rugrg = RUGRD,
    ycoa = YCO.A,
    mtf_per_run = MTF..Runs.,
    plus10 = X10.,
    elu_rtg = ELU.RTG,
    y_rr = Y.RR, 
    fumbles = Fumbles,
    age_at_draft = Age.at.Draft,
  )

RBs_Final_CSV <- RBs_Final_CSV %>% rename(draft_year = year)

## Rearranging the Columns

RBs_Final_CSV <- RBs_Final_CSV %>% 
  relocate(player, draft_year, postion, college_name, ht, wt)


##write.csv(RBs_Final_CSV, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/Capstone_Code/Data/Final_Data_By_Year/RBs_Final_CSV.csv", row.names = FALSE)

## Loading the CSVs for All postions
Final_WR_ALL_Years <- read_csv("Data/Cleaned_Data/Final_WR_ALL_Years.csv")
View(Final_WR_ALL_Years)

RBs_Final_CSV <- read_csv("Data/Cleaned_Data/RBs_Final_CSV.csv")
View(RBs_Final_CSV)

DT_Data <- read_csv("Data/Cleaned_Data/DT_Data.csv")
View(DT_Data)

DE_Data <- read_csv("Data/Cleaned_Data/DE_Data.csv")
View(DE_Data)

QB_Data <- read_csv("Data/Cleaned_Data/QB_Data.csv")
View(QB_Data)

library(janitor)
compare_df_cols(Final_WR_ALL_Years,RBs_Final_CSV,DT_Data,DE_Data,QB_Data, return= "mismatch")

#Rearranging the columns of the WR data set
Final_WR_ALL_Years <- Final_WR_ALL_Years %>% 
  relocate(player, draft_year, pos, college_name, ht, wt)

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

#fixing issues in DT CSV
DT_Data <- DT_Data %>%
  rename(
    rush_defense_grade = `_run_defense_grade`
  )

## Cleaning DT pos column

DT_Data <- DT_Data %>% mutate(pos = "DT")
view(DT_Data)
# write.csv(DT_Data, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/INFO_698_Capstone_NFL_Dashboard/Data/Cleaned_Data/DT_Data.csv", row.names = FALSE)

#Renaming Columns in DE CSV
DE_Data <- DE_Data %>%
  rename(
    player = `Prospects:`,
    draft_year = year,
    pos = postion,
    three_cone = `3cone`,
  )
# write.csv(DE_Data, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/INFO_698_Capstone_NFL_Dashboard/Data/Cleaned_Data/DE_Data.csv", row.names = FALSE)

#Renaming Columns in QB csv
QB_Data <- QB_Data %>%
  rename(
    three_cone = `3cone`
  )

# write.csv(QB_Data, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/INFO_698_Capstone_NFL_Dashboard/Data/Cleaned_Data/QB_Data.csv", row.names = FALSE)

## Combining the Data frames into one DF with missing values being NA Adding DT to the final CSV

combined_df <- bind_rows(Final_WR_ALL_Years,RBs_Final_CSV, DT_Data, DE_Data, QB_Data)
view(combined_df)

## Cleaning the data frame to replace collegenames with NA values

combined_df <- combined_df %>%
  # First, drop the completely empty NA rows at the bottom of your CSV
  filter(!is.na(player)) %>% 
  mutate(college_name = case_match(
    player,
    "DaeSean Hamilton"      ~ "Penn St.",
    "KeeSean Johnson"       ~ "Fresno St.",
    "Olabisi Johnson"       ~ "Colorado St.",
    "Mecole Hardman Jr."    ~ "Georgia",
    "Terry McLaurin"        ~ "Ohio St.",
    "D.K. Metcalf"          ~ "Ole Miss",
    "Terry Godwin II"       ~ "Georgia",
    "James Proche II"       ~ "Southern Methodist",
    "Gabe Davis"            ~ "Central Florida",
    "KJ Hamler"             ~ "Penn St.",
    "CeeDee Lamb"           ~ "Oklahoma",
    "Henry Ruggs III"       ~ "Alabama",
    "Dez Fitzpatrick"       ~ "Louisville",
    "Terrace Marshall Jr."  ~ "Louisiana St.",
    "Joshua Palmer"         ~ "Tennessee",
    "Demetric Felton Jr."   ~ "UCLA",
    "Racey McMath"          ~ "Louisiana St.",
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

combined_df <- combined_df %>%
  mutate(
    pos = str_trim(pos), # Removes any accidental leading/trailing spaces
    pos = if_else(pos %in% c("DE", "DL", "DE, DL"), "DE", pos)
  )

### Resubmit if anything changes above
write.csv(combined_df, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/INFO_698_Capstone_NFL_Dashboard/Data/Cleaned_Data/Combined_Data.csv", row.names = FALSE)




