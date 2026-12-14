library(xgboost)
library(ranger)
source("features.R")
bundle <- readRDS("data/fit.rds")
method <- bundle$method
g <- read.csv("gain_raw.csv")
labels <- c(Temperature="Outdoor temperature",Temperature4h="Four-hour temperature",
  Humidity="Relative humidity",Wind="Wind speed",CoolingGap="Temperature above setpoint",
  GapByArea="Cooling gap × floor area",FloorArea="Floor area",Occupants="Occupancy",
  Setpoint="Cooling setpoint",CentralSEER="Central AC rating",RoomEER="Room AC rating",
  HeatPump="Heat pump",CeilingR="Ceiling insulation",HotHumid="Climate region",
  HourSin="Hour of day",HourCos="Hour of day",HourSin2="Hour of day",HourCos2="Hour of day",Weekend="Weekend")
g$group <- unname(labels[g$Feature])
stopifnot(!anyNA(g$group))
write.csv(aggregate(Gain~group,g,sum),"gain.csv",row.names=FALSE)
# Aggregate only after predicting each home. Keep segment peaks and coincident contributions separate.
grp <- list("Climate region"=homes$zone,"Floor area"=as.character(cut(homes$area,
  c(-Inf,1.5,2.5,Inf),right=FALSE,labels=c("Under 1,500 ft²","1,500–2,499 ft²","2,500+ ft²"))),
  "Occupants"=ifelse(homes$people<=2,"1–2 people","3+ people"),"County code"=homes$county)
aggregate_groups <- function(mat) unlist(lapply(grp,function(v) as.vector(t(rowsum(mat,v)))),use.names=FALSE)
segments <- do.call(rbind,lapply(names(grp),function(n){
  z <- table(grp[[n]])
  data.frame(dimension=n,segment=rep(names(z),each=744),homes=rep(as.integer(z),each=744),time=dates)
}))
segments$observed <- aggregate_groups(use)
series <- data.frame(time=dates,observed=colSums(use))
predict_month <- function(...){
  do.call(cbind,lapply(chunks(1:744),function(h)estimate(bundle$model,method,make_x(h,...))))
}
for(key in c("baseline","C","F")){
  cat(key,date(),"\n")
  shift <- switch(key,baseline=0,C=5,F=25/9)
  m <- predict_month(shift=shift)
  segments[[key]] <- aggregate_groups(m)
  series[[key]] <- colSums(m)
  if(key=="baseline") next
  # Only re-predict homes whose inputs change, in daily blocks.
  changes <- list(set=list(setting=replace(S,eligible,72)),ac=list(ac=replace(A,A=="AC, SEER 10","AC, SEER 15")),
                  ins=list(ins=replace(I0,low,"R-30")))
  targets <- list(set=eligible,ac=A=="AC, SEER 10",ins=low)
  for(k in names(changes)){
    i <- targets[[k]]
    total <- colSums(m[!i,,drop=FALSE])
    for(h in chunks(1:744)){
      x <- do.call(make_x,c(list(hours=h,shift=shift),changes[[k]]))
      sub <- x[rep(i,length(h)),,drop=FALSE]
      y <- switch(method,linear=cbind(1,sub)%*%bundle$model,forest=predict(bundle$model,data=sub,num.threads=4)$predictions,boost=predict(bundle$model,sub))
      total[h] <- total[h]+colSums(matrix(pmax(0,as.numeric(y)),nrow=sum(i)))
    }
    series[[paste0(key,"_",k)]] <- total
  }
}
for(group in names(grp)) for(nm in c("observed","baseline","C","F")){
  i <- segments$dimension==group
  stopifnot(max(abs(rowsum(segments[[nm]][i],segments$time[i])[,1]-series[[nm]]))<1e-5)
}
p <- do.call(rbind,lapply(names(series)[-1],function(k){
  a <- series[[k]]
  data.frame(case=k,peak=max(a),at=dates[which.max(a)],total=sum(a))
}))
print(p)
series$cooling <- colSums(cool)
series$temperature <- colMeans(T0[county,])
series$humidity <- colMeans(t(W[,"humidity",])[county,])
limits <- data.frame(max_temp=max(T0),above_C=mean(T0[county,]+5>max(T0)),above_F=mean(T0[county,]+25/9>max(T0)))
write.csv(limits,"limits.csv",row.names=FALSE)
write.csv(series,"hourly.csv",row.names=FALSE)
write.csv(segments,"segments.csv",row.names=FALSE)
write.csv(p,"peaks.csv",row.names=FALSE)
