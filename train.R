# Run from the project root. All inputs for the target hour are known in advance.
library(dplyr)
library(lubridate)
library(xgboost)
set.seed(42)

raw <- read.csv("data/july.csv", check.names = FALSE, fileEncoding = "latin1")
names(raw) <- trimws(names(raw))
d <- raw |>
  mutate(time = mdy_hm(time, tz = "UTC"), demand = total_energy_demand) |>
  arrange(bldg_id, time)
stopifnot(nrow(d) == 34224, !anyNA(d$time), all(is.finite(d$demand)))
hours <- split(d$time, d$bldg_id)
stopifnot(length(hours) == 46, all(vapply(hours, function(t) {
  length(t) == 744 && all(diff(as.numeric(t)) == 3600)
}, logical(1))))

# Shift first so rolling averages never include the hour being forecast.
past_mean <- function(x, n) {
  as.numeric(stats::filter(lag(x), rep(1/n, n), sides = 1))
}
features <- d |>
  group_by(bldg_id) |>
  mutate(hour = hour(time), weekday = wday(time, week_start = 1),
         weekend = as.integer(weekday >= 6),
         temperature = lag(Dry_Bulb_Temperature),
         humidity = lag(Relative_Humidity), wind = lag(Wind_Speed),
         lag1 = lag(demand), lag2 = lag(demand, 2), lag3 = lag(demand, 3),
         lag24 = lag(demand, 24), lag48 = lag(demand, 48),
         lag72 = lag(demand, 72), lag168 = lag(demand, 168),
         avg3 = past_mean(demand, 3), avg24 = past_mean(demand, 24),
         avg72 = past_mean(demand, 72)) |>
  ungroup() |>
  select(in.sqft, in.occupants, in.cooling_setpoint, hour:avg72)
features$same_hour <- rowMeans(features[c("lag24","lag48","lag72","lag168")], na.rm = TRUE)
# Encode each equipment/category label separately. Missing categories get their own flag.
indicators <- function(x, prefix) {
  x <- as.character(x)
  x[is.na(x)] <- "Unknown"
  m <- model.matrix(~ factor(x) - 1)
  colnames(m) <- make.names(paste(prefix, sort(unique(x))), unique = TRUE)
  m
}
X <- cbind(as.matrix(features), indicators(d$in.insulation_ceiling, "ceiling"),
           indicators(d$in.hvac_cooling_efficiency, "cooling"))
X[is.nan(X)] <- NA_real_
y <- d$demand
train <- day(d$time) <= 18
validation <- day(d$time) %in% 19:24
test <- day(d$time) >= 25
stopifnot(sum(test) == 7728, !anyNA(X[test, ]))

# Choose tree depth on July 19–24. A missed peak counts twice as much as a false alarm.
fit <- function(rows, depth) {
  xgb.train(params = list(objective = "reg:squarederror", tree_method = "hist",
                          max_depth = depth, eta = 0.06, nthread = 2),
            data = xgb.DMatrix(X[rows, ], label = y[rows]), nrounds = 200, verbose = 0)
}
score <- function(actual, predicted, cutoff) {
  high <- actual > cutoff
  alert <- predicted > cutoff
  data.frame(RMSE = sqrt(mean((actual - predicted)^2)),
             Recall = mean(alert[high]), Missed = sum(high & !alert),
             False_alarms = sum(!high & alert))
}
depths <- c(4L, 6L, 8L)
loss <- sapply(depths, function(depth) {
  pred <- predict(fit(train, depth), X[validation, ])
  s <- score(y[validation], pred, quantile(y[train], .75))
  s$RMSE + (2*s$Missed + s$False_alarms) / sum(validation)
})
best <- depths[which.min(loss)]
print(data.frame(depths, loss))
model <- fit(!test, best)
forecast <- predict(model, X[test, ])
stopifnot(all(is.finite(forecast)))
# Freeze the original dashboard cutoff for a like-for-like retrospective comparison.
cutoff <- 1.452967643737793
predictions <- list(Previous_hour = X[test,"lag1"], Yesterday = X[test,"lag24"], XGBoost = forecast)
results <- do.call(rbind, lapply(predictions, function(p) score(y[test], p, cutoff)))
print(results)
write.csv(results, "results.csv")
saveRDS(model, "data/model.rds")
output <- data.frame(time = format(d$time[test], "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                     actual = y[test], predicted = forecast, previous = X[test,"lag1"])
write.csv(output, "data/forecast.csv", row.names = FALSE)
