# CostlyLiving Dashboard
The Cost of Living: Gross Rent as a Percentage of Household Income in the United States

An interactive data dashboard examining rent burden patterns across U.S. states using 2023 American Community Survey data.

## Purpose
This dashboard visualizes how rent burdens vary across U.S. states and regions, helping users understand where Americans face the greatest financial pressure from housing costs. Rent burden is defined as spending more than 30% of household income on rent.

### Team WAxData - Authors

-   Anum Razak Nazeer Kasim - Regional Analysis (https://github.com/AnumRNK04))

-   Laila O. - Geographic Mapping (https://github.com/Laila273)

-   Ankita Kamti - Distribution Analysis (https://github.com/akamti)

Course: BIS 412 Advanced Data Visualization, University of Washington Bothell
Instructor: Prof. Caleb Trujillo

# Accessing the Dashboard

-  Live Dashboard (Shiny): http://127.0.0.1:5038/

-  Install required packages:

install.packages(c("tidyverse", "tidycensus", "sf", 
                   "maps", "viridis", "janitor", 
                   "plotly", "tigris"))
                   
Get a Census API key at https://api.census.gov/data/key_signup.html, then:

library(tidycensus)
census_api_key("66865b7e5668c3cab8811b53aab8bbe870af83ac", install = TRUE)
Run the analysis:
rrmarkdown::render("CostOfLiving_WAxData.Rmd")

# Data Source

-  Source: U.S. Census Bureau American Community Survey (ACS) Table B25070
-  Year: 2023 (5-Year Estimates, 2019-2023)
-  Geography: State-level data for all 50 states + DC

## Definitions:

-  Cost-burdened: Paying 30%+ of income on rent + utilities
-  Severely cost-burdened: Paying 50%+ of income on rent + utilities


# Key Findings

-  West and Northeast regions show highest rent burdens (45-50% of renters cost-burdened)
-  Midwest region has most affordable rental markets (~39% cost-burdened)
-  Strong correlation between moderate burden (30%+) and severe burden (50%+)
-  Coastal states face significantly higher housing cost pressures


# Methodology

1. Retrieved ACS Table B25070 via tidycensus package
2. Cleaned and calculated aggregate burden categories
3. Assigned states to Census regions
4. Generated interactive visualizations using ggplot2 and plotly

## Limitations:

-  5-year estimates reflect 2019-2023 period
-  Sampling variability present in all estimates
-  Analysis limited to renters (excludes homeowners)
-  Some households excluded due to missing income data


## Links

-  Original Challenge: https://github.com/UWB-Adv-Data-Vis/CostlyLiving
-  Course Repository: https://github.com/UWB-Adv-Data-Vis
-  Census Data: data.census.gov


## Citation

Kasim, A.R.N., Othmane, L., & Kamti, A. (2025). CostlyLiving Dashboard. 
University of Washington Bothell. https://github.com/UWB-Adv-Data-Vis-2025-Autumn/costlyliving-waxdata

## Data Source:

U.S. Census Bureau. (2023). American Community Survey 5-Year Estimates, 
Table B25070. Retrieved from https://data.census.gov