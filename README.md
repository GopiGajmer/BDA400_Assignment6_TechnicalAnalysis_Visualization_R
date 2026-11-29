# BDA400: Data Science Tools and Techniques
## Assignment 6 — Technical Analysis using R, Visualization Phase

* **Student Name:** Gopi Sharan Gajmer Sunar
* **Course:** BDA400 — Data Science Tools and Techniques
* **Assignment:** Assignment 6 (Visualization Phase)
* **Due Date:** Session 15
* **Repository Link:** https://github.com/GopiGajmer/BDA400_Assignment6_TechnicalAnalysis_Visualization_R

### Project Description
This project implements an interactive portfolio visualization dashboard using **R Shiny**, **ggplot2**, and **quantmod**. The dashboard retrieves live historical stock market data from Yahoo Finance, supports Daily, Weekly, and Monthly time-frame aggregation, visualizes price movements across Line Graph, Area Chart, and Candlestick formats, dynamically toggles Moving Averages, RSI, and MACD indicator overlays, and annotates Buy/Sell crossover trading signals directly onto the price chart.

### How to Run the Dashboard
1. Install required R packages if not already installed:
   ```r
   install.packages(c("shiny", "ggplot2", "quantmod"))
   ```
2. Open `app.R` in RStudio or Visual Studio Code, or run from an R console:
   ```r
   shiny::runApp("app.R")
   ```
