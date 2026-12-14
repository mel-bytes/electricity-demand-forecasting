# Run once in RStudio to install dashboard dependencies.
packages <- c("shiny","bslib","ggplot2","dplyr","plotly","DT")
missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
