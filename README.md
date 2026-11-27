# Magic: The Gathering Collection Analytics

### An R-Based Data Management and Statistical Analysis Project

## Project Overview

This project uses R to maintain and analyze historical price data for a personal Magic: The Gathering trading card collection.

What began as a way to track collection value developed into a recurring data analytics workflow that processes weekly CSV exports, maintains historical records, and calculates statistics to evaluate individual card price movements.

The project combines data cleaning, record matching, statistical modeling, and visualization.

## Project Objectives

- Maintain a historical database of trading card prices.
- Update collection records using weekly CSV exports.
- Identify new acquisitions and changes in listed inventory.
- Maintain separate historical records for sold cards.
- Analyze short-term and long-term price movements.
- Prepare analytical data for visualization in Tableau.

## Technical Tools

- **R:** Data processing and statistical analysis
- **Tidyverse:** Data manipulation, joins, and transformations
- **Linear Regression:** Modeling historical price trends
- **CSV:** Data storage and weekly updates
- **Tableau:** Interactive data visualization

## Project Workflow

The project consists of three primary R scripts.

### 1. Collection Price Updates

`01_update_collection.R`

Processes weekly collection exports and updates the master dataset.

Key functions include:
- Matching cards using multiple identifying attributes.
- Identifying newly acquired cards.
- Updating quantities and listed inventory.
- Appending new historical price observations.
- Checking for duplicate records.

### 2. Sold Card Tracking

`02_update_sold_cards.R`

Maintains a separate dataset for cards that have been sold.

The script identifies new sold-card records, updates historical price information, and checks changes in the number of records.

### 3. Statistical Analysis

`03_calculate_metrics.R`

Calculates metrics for evaluating historical card prices.

| Metric | Description |
|---|---|
| Net Change | Difference between current market price and purchase price |
| Percentage Change | Net change relative to purchase price |
| Historical High/Low | Maximum and minimum observed prices |
| Time Since High/Low | Days since the earliest observed occurrence of the high or low |
| Time-Weighted Average | Average price weighted by elapsed time between observations |
| Price Stability | Duration of the most recent consecutive observations within ±5% of the latest price |
| Previous-Observation Change | Price difference between the two selected recent observations |
| Trend Rate | Estimated weekly percentage change from log-linear regression |
| Trend R² | Proportion of variation in log-prices explained by the fitted time trend |

### Statistical Modeling

To estimate historical price trends, the project fits a log-linear regression model:

**ln(Price) = β₀ + β₁ × Days**

The estimated weekly percentage change is calculated as:

**Weekly Trend (%) = (e^(7β₁) − 1) × 100**

The model's R² is also calculated to evaluate how closely the observed log-prices follow the fitted trend.

These statistics describe historical price behavior and should not be interpreted as guaranteed future returns.

## Data Visualization

The resulting analytical dataset is used in Tableau to explore collection value, individual card performance, and historical pricing trends.

*Dashboard screenshots will be added here.*

## Repository Notes

The scripts reflect an ongoing personal analytics workflow. They require appropriately formatted weekly CSV exports and master datasets.

Local file paths have been excluded from the public versions. The repository is intended to showcase the data processing and statistical methods used in the project rather than provide a fully automated application.

## Future Improvements

- Automate weekly date selection.
- Improve validation and error handling.
- Reduce manual configuration.
- Expand interactive visualizations.
- Improve reproducibility using sample datasets.
