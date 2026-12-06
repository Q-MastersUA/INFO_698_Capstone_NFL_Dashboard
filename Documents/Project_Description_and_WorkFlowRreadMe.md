# Gridiron Analytics Platform — NFL Draft Prospect Evaluation Dashboard
   This repository is strictly for academic capstone demonstration. Public deployment requires securing formal licensing and permissions from third-party sports data providers.

**Repository:** [https://github.com/Q-MastersUA/INFO_698_Capstone_NFL_Dashboard](https://github.com/Q-MastersUA/INFO_698_Capstone_NFL_Dashboard)  
**Author:** Quenten Masters  
**Course:** INFO 698 Capstone Project — University of Arizona  
**Faculty Advisor:** Dr. Anna Leach  
**Instructor:** Dr. Nitika Sharma  

---

## Project Overview

The **Gridiron Analytics Platform** is an interactive **R Shiny** web application designed to centralize collegiate football production statistics and NFL Combine athletic testing data into a single evaluation interface. Built to address the fragmentation and paywall barriers of existing football scouting tools, the dashboard enables users to:

- Compare prospects against historical players using custom statistical and athletic similarity engines.
- Dynamically weight similarity metrics to customize overall player comparisons.
- Visualize multi-metric player profiles using normalized, row-linked interactive radar charts.
- Simulate hypothetical or incoming draft prospects through a custom prospect entry tool.

---

## End-to-End Capstone Workflow

### 1. Problem Definition & Literature Review

- Conducted market and literature research across existing football analytics platforms (e.g., Pro Football Focus, Pro-Football-Reference) and academic sports analytics studies.
- Defined core functional deliverables in the capstone proposal: Interactive Player Comparison Tool, Overall Weighted Player Comparison, and Custom Prospect Simulation.

### 2. Data Collection, Schema Design & Cleaning

- Collected collegiate production statistics and athletic combine testing records across multiple sources for Wide Receivers (`WR`), Running Backs (`RB`), Defensive Tackles (`DT`), and more.
- Resolved data cleaning challenges including misspelled college names, inconsistent institutional abbreviations, player name mismatches across platforms, and missing values.
- Exported the unified, cleaned dataset to `Data/Cleaned_Data/Combined_Data.csv`.

### 3. Similarity Engine Development

- Designed custom R similarity calculation functions (`get_stat_comps` and `get_athletic_comps`) in `R_Scripts/Calculating_Similarities.R`.
- Implemented position-aware metric selection, directional inversion for lower-is-better metrics (e.g., 40-yard dash, shuttle, three-cone drill, drop rate), and dynamic weighting logic through iterative testing.

### 4. Iterative R Shiny Dashboard Development

Built and refined the application across three documented prototypes in `App/app_template.R`:

- **Prototype 1 (`ui` / `server`):** Established the baseline `fluidPage` and `sidebarLayout` interface, position and player selectors, and top-5 statistical and athletic similarity tables (`DT`).
- **Prototype 2 (`ui_2` / `server_2`):** Added position-filtered reactive datasets, row-click table interactivity, and overlapping `plotly` radar charts with percentile-rank scaling.
- **Prototype 3 (`ui_3` / `server_3`):** Added the **Custom Prospect Entry** tab (`custom_tab`), dynamic position-specific numeric inputs, `eventReactive` row-binding (`bind_rows`) for synthetic prospects, and min-max normalized radar visualizations.

Built and refined the Final application in `App/Final_app.R`:
---

## Repository Structure & File Inventory

```text
INFO_698_Capstone_NFL_Dashboard/
├── App/
   └──Final_Dashboard
      └──Final_app.R                   # Final Demo Dashboard ready for use
│  └── app_template.R                  # R Shiny UI and Server code (Prototypes 1–3)
├── R_Scripts/
│   └── Calculating_Similarities.R      # Custom statistical & athletic similarity functions
├── Data/
│   └── Cleaned_Data/
│       └── Combined_Data.csv           # Cleaned collegiate production & combine dataset
├── Capstone_Code.Rproj                 # RStudio project configuration
└── README.md                           # Full project documentation
```

---

## Data Documentation & Access Limitations

- **Included Data:** `Data/Cleaned_Data/Combined_Data.csv` contains the cleaned, merged dataset used to power the academic prototype, including player identifiers, position groups (`WR`, `RB`, `DT`,`DE`, `QB`), collegiate production metrics (e.g., `receptions`, `yards`, `yards_per_route_run`, `drop_rate`, `rushing_grade`, `pass_rush_grade`), and combine testing metrics (e.g., `height_in`, `wt`, `ras`, `forty_yard_dash`, `vert`, `broad`, `shuttle`, `three_cone`).
- **Data Access & Licensing Notice:** This repository is strictly for academic capstone demonstration. Public deployment requires securing formal licensing and permissions from third-party sports data providers.

---

## Code Annotations & Reproducibility

### Prerequisites

Install [R](https://cran.r-project.org/), [RStudio](https://posit.co/download/rstudio-desktop/), and the required packages:

```r
install.packages(c("shiny", "tidyverse", "DT", "plotly"))
```

### Running the Application Locally

1. Clone the repository:

   ```bash
   git clone [https://github.com/Q-MastersUA/INFO_698_Capstone_NFL_Dashboard.git](https://github.com/Q-MastersUA/INFO_698_Capstone_NFL_Dashboard.git)
   ```

2. Open `Capstone_Code.Rproj` in RStudio.
3. Open `App/app_template.R` and click **Run App** (or run `shiny::runApp("App/app_template.R")` in the R console).

---

## Limitations & Future Work

- **Code Consolidation:** Refactoring the three prototype blocks in `App/app_template.R` into a single modular production script.
- **Rookie Season Projection (Feature 3):** Integrating historical NFL draft-round selections (Rounds 1–7) and rookie-year production to display projected outcome ranges.
- **Multi-Metric Leaderboard Search (Feature 2):** Adding range sliders and filters for college, conference, and draft position.
- **Stretch Goals:** Exploring weighted machine learning similarity models and automated data ingestion pipelines pending third-party data permissions.