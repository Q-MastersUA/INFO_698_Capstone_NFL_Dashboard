---
title: "Initial Data Cleaning Capstone Project"
author: "Quenten Masters"
date: "`r Sys.Date()`"
output:
  pdf_document: default
html_document: default
---
  
# Loading Libraries
library(tidyverse)
library(gapminder)
library(dplyr)
library(readr)
#Set Working Directory
setwd("C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/Capstone_Code")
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
##write.csv(Final_WR_ALL_Years, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/Capstone_Code/Data/Final_Data_By_Year/Final_WR_ALL_Years.csv", row.names = FALSE)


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


## write.csv(RBs_Final_CSV, "C:/Users/qmast/OneDrive - University of Arizona/Documents/Fall 2026/INFO 698 CAPSTONE/INFO_698_Capstone/Capstone_Code/Data/Final_Data_By_Year/RBs_Final_CSV.csv", row.names = FALSE)





