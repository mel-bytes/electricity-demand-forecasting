# Check published totals and metrics from the small summary files.
h <- read.csv("hourly.csv")
v <- read.csv("validation.csv")
s <- read.csv("scores.csv")
p <- read.csv("peaks.csv")
g <- read.csv("segments.csv")
stopifnot(nrow(h)==744,nrow(v)==168,nrow(s)==3,all(is.finite(as.matrix(h[-1]))),
  max(abs(tail(h$observed,168)-v$actual))<1e-6,all(h$cooling<=h$observed),
  length(unique(g$segment[g$dimension=="County code"]))==46)
for(i in 1:3) stopifnot(abs(sqrt(mean((v[[i+1]]-v$actual)^2))-s$hourly_rmse[i])<1e-6)
for(i in seq_len(nrow(p))) stopifnot(abs(max(h[[p$case[i]]])-p$peak[i])<1e-6)
for(d in unique(g$dimension)){
  z <- g[g$dimension==d,]
  stopifnot(all(rowsum(z$homes,z$time)==5710))
  for(k in c("observed","baseline","C","F"))
    stopifnot(max(abs(rowsum(z[[k]],z$time)[,1]-h[[k]]))<1e-5)
}
if(file.exists("data/power.rds")){
  data <- readRDS("data/power.rds")
  stopifnot(identical(dim(data$use),c(5710L,744L)),max(abs(colSums(data$use)-h$observed))<1e-5)
}
message("All checks passed.")
