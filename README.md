# Gridiron Analytics Platform — NFL Draft Prospect Evaluation Dashboard

An interactive **R Shiny** web application built for the **INFO 698 Capstone Project** at the University of Arizona. The Gridiron Analytics Platform centralizes collegiate football production statistics and athletic combine testing data into a single interface for evaluating NFL Draft prospects and identifying historical player comparisons ("comps").

---

## Features

- **Statistical & Athletic Similarity Comps:** Select a position group (`WR`, `RB`, `DT`) and a target prospect to generate top-5 historical player comparisons based on collegiate production and combine testing metrics.
- **Interactive Radar Charts:** Click any row in the similarity tables to dynamically compare the target prospect against a historical match using normalized `plotly` polar/radar charts.
- **Weighted Similarity Comparisons:** Adjust how individual similarity metrics are weighted to customize overall player comparisons.
- **Custom Prospect Entry:** Input hypothetical or incoming prospect stats and combine measurements to simulate similarity matches and visual profiles on the fly.

---

## Repository Structure

```text
INFO_698_Capstone_NFL_Dashboard/
├── App/  
        Final_Dashboard
│   └── app_template.R                  # Main R Shiny application (UI & Server)
├── R_Scripts/
│   └── Calculating_Similarities.R      # Custom similarity calculation functions
├── Data/
│   └── Cleaned_Data/
│       └── Combined_Data.csv           # Cleaned collegiate & combine dataset
├── Capstone_Code.Rproj                 # RStudio project file
└── README.md
```

---

## Tech Stack

- **Language:** R
- **Framework:** Shiny
- **Core Packages:** `shiny`, `tidyverse` (`dplyr`, `tidyr`, `readr`, `tibble`), `DT`, `plotly`
- **Data Modeling:** MySQL Workbench (relational schema design)

---

## Getting Started

### Prerequisites

Make sure you have [R](https://cran.r-project.org/) and [RStudio](https://posit.co/download/rstudio-desktop/) installed, along with the required packages:

```r
install.packages(c("shiny", "tidyverse", "DT", "plotly"))
```

### Running the App Locally

1. Clone the repository:

   ```bash
   git clone [https://github.com/Q-MastersUA/INFO_698_Capstone_NFL_Dashboard.git](https://github.com/Q-MastersUA/INFO_698_Capstone_NFL_Dashboard.git)
   ```

2. Open `Capstone_Code.Rproj` in RStudio.
3. Open `App/Final_Dashboard/Final_app.R` and click **Run App** (or run `shiny::runApp("App/app_template.R")` in the R console).
    3A. If **Run App** results in an Error highlight the code manuelly from the Loading Libraries Section to the end of code

---

## Limitations & Future Work

- **Data Access:** This project is an academic prototype. Public deployment requires securing proper data licensing and permissions from third-party sports data providers.
- **Planned Enhancements:**
  - Refactoring prototype code into a modular production structure.
  - Adding a **Rookie Season Projection** module (Rounds 1–7 outcome ranges).
  - Expanding multi-metric leaderboard filters (college, conference, draft position).
  - Exploring weighted machine learning similarity models and automated data pipelines.

---

## Author

- **Author:** Quenten Masters
- **Course:** INFO 698 Capstone Project — University of Arizona
- **Faculty Advisor:** Dr. Anna Leach
- **Instructor:** Dr. Nitika Sharma