# EnergyDemand | One-hour electricity demand forecasting

Can a utility flag unusually high demand one hour ahead? This R project compares XGBoost with two simple forecasting rules across 46 buildings in July 2018.

![R Shiny dashboard](preview.png)

## Open in RStudio

1. Unzip the entire folder and open GridScope.Rproj.
2. Run `source("setup.R")` once in the Console. Use a recent R version and update bslib if value_box_theme is unavailable.
3. Open app.R and click **Run App**. To use port 7454, stop other apps on that port and run `shiny::runApp(".", port = 7454, launch.browser = TRUE)` instead.

The GitHub app reads hourly means, counts and grouped measurements from five CSV files beside app.R. Keep groups.csv, humidity.csv, monthly.csv, temperature.csv and test.csv in the project root. The results require no private files or training step. The dashboard uses Shiny, bslib, ggplot2, dplyr, Plotly and DT. All project code is R.

## Reading the dashboard

- **Executive overview** covers July 1–31. The highest of 744 hourly means occurred on July 3 at 16:00, about 83% above the monthly mean across the 46 buildings.
- **Demand analysis** starts with all 34,224 observations. Filter by floor area, compare occupancy groups, inspect weather associations or export group summaries.
- **Model performance** isolates 7,728 test observations from July 25–31. Its period selector is independent of the monthly filters. Forecast, diagnostics and predictions use only this test period.

The public plots and exports show hourly means or group summaries. The diagnostics scatterplot and heatmap use hourly means. Weather bins with fewer than five observations per size category are omitted. The confusion matrix, recall and accuracy use the underlying counts for all 7,728 building-hours. RMSE uses the sum of individual squared errors divided by the number of observations, followed by the square root.

![Model performance](forecast.png)

## Results

The full test week includes 1,659 detections, 309 misses, 297 false alarms and 5,463 correct low predictions. Classification accuracy was 92.2%.

| July 25–31 | RMSE (kWh) | High-demand recall | Missed | False alarms |
|---|---:|---:|---:|---:|
| Same hour yesterday | 0.548 | 76.3% | 467 | 484 |
| Previous hour | 0.474 | 79.5% | 404 | 403 |
| XGBoost | 0.365 | 84.3% | 309 | 297 |

XGBoost caught 1,659 of 1,968 high-demand building-hours. It missed 95 fewer cases than the previous-hour rule and raised 106 fewer false alarms. At 8 p.m. it missed 14 cases, compared with 104 in the earlier weather-only study. The R model's largest remaining hourly miss count was 22 at 8 a.m.

The cutoff is fixed at the original weather model's test-week prediction upper quartile (1.452967643737793). This is a retrospective comparison. The test period informed the redesign. Validate on another month with a preselected utility threshold before deployment. The sample cannot establish aggregate grid load or dollar savings. Energy use is measured in kWh per hourly interval. Weather variables use °C and relative humidity (%). Floor area is in ft².

## Reproduce the analysis

The local data/july.csv contains only the 11 required columns from the course file. For the public copy, create data/ and put the original Modified_File_With_Total_Energy_Demand 1.csv there as july.csv. The script accepts the original headers with trailing spaces. It expects a complete hourly panel of 46 buildings in July 2018.

```r
install.packages(c("xgboost", "lubridate", "rmarkdown", "knitr"))
source("train.R")
source("summarize.R")
rmarkdown::render("report.Rmd")
```

Run from the project root. Training overwrites data/model.rds, data/forecast.csv and results.csv. Run the summary script shown above and restart Shiny to refresh the public results. The dashboard can run without XGBoost installed. The report uses saved summary results. Tested with R 4.5.0 and xgboost 1.7.11.1. Other versions can yield different scores.

The model uses building attributes, calendar variables, previous-hour weather, and demand lags and moving averages calculated separately for each building. At every step, the previous meter reading is assumed available. Early missing history is handled by XGBoost. July 1–18 was used for training and July 19–24 for selecting tree depth. Validation loss combines RMSE with twice the miss rate plus the false alarm count divided by all observations, with both error counts normalized by validation size. Depth 6 won. The final fit uses July 1–24 and evaluates the following week (7,728 observations).

[Training script](train.R) · [R Markdown report](report.Rmd)

