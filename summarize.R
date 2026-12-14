# Run from the project root after training. Only aggregate summaries go into Git.
library(dplyr)
raw <- read.csv("data/july.csv", check.names=FALSE, fileEncoding="latin1")
names(raw) <- trimws(names(raw))
m <- raw |> transmute(time=as.POSIXct(time,format="%m/%d/%y %H:%M",tz="UTC"),
  area=case_when(in.sqft<1500 ~ "Under 1,500",in.sqft<2500 ~ "1,500 to 2,499",TRUE ~ "2,500 or more"),
  occupants=in.occupants, temperature=Dry_Bulb_Temperature, humidity=Relative_Humidity,
  actual=total_energy_demand, building=bldg_id)
f <- read.csv("data/forecast.csv")
cutoff <- 1.452967643737793
stopifnot(nrow(m)==34224,nrow(f)==7728,all(table(m$time)==46),all(table(f$time)==46))
save_table <- function(d,name) write.csv(d,paste0(name,".csv"),row.names=FALSE)
m |> group_by(time) |> summarise(load=mean(actual)) |> mutate(time=format(time,"%Y-%m-%d %H:%M:%S",tz="UTC")) |> save_table("monthly")
f |> mutate(high=actual>cutoff, alert=predicted>cutoff) |> group_by(time) |>
  summarise(cases=n(), detected=sum(high & alert), missed=sum(high & !alert),
    false_alarms=sum(!high & alert), correct_low=sum(!high & !alert),
    baseline_missed=sum(high & previous<=cutoff), squared_error=sum((actual-predicted)^2),
    actual_mean=mean(actual), predicted_mean=mean(predicted)) |> save_table("test")
m |> group_by(area,occupants) |> summarise(buildings=n_distinct(building),
  observations=n(),load=mean(actual),.groups="drop") |> save_table("groups")
for (field in c("temperature","humidity")) {
  width <- if(field=="temperature") 2 else 5
  m |> mutate(bin=floor(.data[[field]]/width)*width+width/2) |> group_by(area,bin) |>
    summarise(observations=n(),load=mean(actual),.groups="drop") |>
    filter(observations>=5) |> save_table(field)
}
