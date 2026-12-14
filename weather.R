# Export July weather using the original county files. Both scenarios start from the same data.
a <- readRDS("data/static.rds")
w <- data.frame(county=rep(a$counties,each=744),time=rep(a$dates,length(a$counties)),
  temperature_C=c(a$W[,1,]),humidity_pct=c(a$W[,2,]),wind_m_s=c(a$W[,3,]))
w$plus5C_C <- w$temperature_C+5
w$plus5F_C <- w$temperature_C+25/9
stopifnot(nrow(w)==34224,!anyDuplicated(w[c("county","time")]))
write.csv(w,"data/july_weather.csv",row.names=FALSE)
