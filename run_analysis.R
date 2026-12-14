# Optional. The dashboard already includes results. Run in a fresh R session.
needed <- c("xgboost","ranger","data.table","nanoparquet","rmarkdown","knitr","ggplot2")
missing <- setdiff(needed,rownames(installed.packages()))
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
if(!all(file.exists(c("data/static.rds","data/power.rds")))) source("prepare.R")
for (step in c("weather.R","drivers.R","models.R","scenarios.R")) {
  message("Running ",step)
  source(step,local=new.env(parent=globalenv()))
  gc()
}
rmarkdown::render("report.Rmd",quiet=TRUE)
source("check.R")
