# PC25 Week 17 Final Project — Industry Statistical Analytics & Predictive Intelligence System

- **Author:** Ariel Clemence Arcangel Prado (Section PC25)
- **Date:** December 16, 2026
- **Source Dataset:** `ecommerce_sales_customer_analytics_150k.csv` (`datascikhan/E-Commerce Sales Analytics Dataset`), filtered to Completed USD orders (`N = 67,922`) with PII columns removed in `05_Cleaned_Dataset.csv`.
- **Required R Packages:** `dplyr`, `ggplot2`, `car`, `pROC`, `shiny`, `rmarkdown`

## How to Run Locally (Relative Paths)
1. Open the project folder in RStudio and clear the workspace: `rm(list = ls())`.
2. Run the analysis pipeline: `source("04_Analysis_Pipeline.R")`.
3. Knit the report: `rmarkdown::render("01_Project_Report.Rmd")`.
4. Launch the dashboard: `shiny::runApp("03_Executive_Dashboard.R")`.
