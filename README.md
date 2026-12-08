# Does Travel Hurt Away Teams? MLS, 2016-2025
Shiv Khanna | STAT 440: Statistical Data Management | Fall 2026

Repo: https://github.com/shiv-khanna/illinois-stat440-fa26

## Files
    01_etl.R            downloads and builds the data
    app.R               Shiny dashboard (Product 1)
    slides.qmd          Quarto slides (Product 2)
    data/raw/           source files (as downloaded)
    data/processed/     analysis tables used by the app and slides

## Packages
    install.packages(c("dplyr", "readr", "tidyr", "stringr", "ggplot2", "maps", "scales",
                       "shiny", "bslib", "DT", "knitr", "rsconnect"))

## Reproduce (working directory = repo folder)
1. source("01_etl.R")      # skips downloads when data/raw already has the files
2. shiny::runApp()          # dashboard
3. quarto render slides.qmd # slides
app.R and slides.qmd read data/processed/ locally and fall back to the public repo URL (DATA_URL)
if the local files are missing, so each file also runs on its own.

