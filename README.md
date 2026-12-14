# GridScope | South Carolina electricity demand

How much more electricity would 5,710 homes use during a hotter July? This R Shiny project compares three predictive models and tests how cooling settings affect peak demand.

![July electricity dashboard](preview.png)

## July 2018 findings

- The 5,710 simulated homes used **13,056.64 kWh** during the peak hour on July 11 at 4 pm.
- Cooling accounted for **59.4%** of peak electricity use and 42.8% of monthly use.
- At the peak, 538 homes had low ceiling insulation and above-average use. They accounted for 13.2% of that hour’s electricity.
- Homes set to 72 °F averaged 4.2% less electricity than homes set to 70 °F. A controlled test in the same homes would help establish actual savings.

## Model comparison

We trained on July 1–24 and tested on July 25–31. Home RMSE measures errors across 959,280 individual readings. Combined RMSE measures errors in 168 hourly totals. Lower values indicate smaller errors.

| Model | Home RMSE (kWh) | Combined RMSE (kWh) |
|---|---:|---:|
| Linear regression | 0.587 | 304.06 |
| Random forest | 0.566 | 175.04 |
| **XGBoost** | **0.550** | **114.78** |

XGBoost had the lowest combined error. It predicted a test-week peak of 10,994.19 kWh against 11,165.99 kWh observed. The predicted peak was 1.54% low. This percentage describes the peak alone.

![Model comparison](comparison.png)

## A hotter July

We changed every county’s hourly temperature by the same amount and kept the homes fixed. The brief left the unit open, so the app includes both Celsius and Fahrenheit.

| Temperature | Modeled peak (kWh) | Change | Peak with setpoint change (kWh) |
|---|---:|---:|---:|
| Original | 13,019.39 | +0.0% | — |
| +5 °F | 14,764.71 | +13.4% | 14,666.43 |
| +5 °C | 15,919.48 | +22.3% | 15,818.95 |

The setpoint scenario moves the 1,060 homes with cooling at 70 °F to 72 °F for July. These are model estimates. Measurements from a pilot would help verify the effect.

![Future electricity demand](future.png)

The totals cover these 5,710 homes before rooftop solar generation. They do not represent statewide demand. No population weights or electricity rates were applied.

## Open the app in RStudio

Unzip the project and open GridScope.Rproj. In the RStudio Console run

```r
source("setup.R")
shiny::runApp(".", launch.browser = TRUE)
```

The app reads small summary files. No model training or household-level downloads are required. Run `source("check.R")` to verify the totals and model scores.

## Reproduce the analysis

The local copy includes two compact files under data/ containing all 4,248,240 home-hours and the weather and building inputs. The public copy can download the original files from the course bucket. To retrain, start a fresh R session and run

```r
source("run_analysis.R")
```

The initial download requires access to the [course data](https://intro-datascience.s3.us-east-2.amazonaws.com/SC-data/static_house_info.parquet) and about 1 GB of disk space. The import caches each building separately so it can resume. The models use more memory than the app. Results were produced using R 4.5.0, ranger 0.17.0 and xgboost 1.7.11.1. Package versions may affect results.

| File | Purpose |
|---|---|
| prepare.R | Read each meter, convert to local July time and verify all 744 hours |
| weather.R | Export original and warmer county temperatures |
| drivers.R | Estimate associations using multiple regression and county-clustered errors |
| features.R and models.R | Build predictors and compare models on a held-out week |
| scenarios.R | Refit the selected model and estimate weather and conservation scenarios |
| report.Rmd | Generate the [technical report](report.html) for download |
| app.R | Display the interactive results |

## Deploy

After configuring your shinyapps.io account in RStudio, run this in the Console. Use the existing app name to update a deployment.

```r
if (!requireNamespace("rsconnect", quietly = TRUE)) install.packages("rsconnect")
rsconnect::deployApp(appDir = ".", appName = "electricity-demand-forecasting",
  appFiles = c("app.R", list.files(pattern = "[.]csv$")))
```

Keep credentials out of the project. Check the published URL in a private window before sharing it.
