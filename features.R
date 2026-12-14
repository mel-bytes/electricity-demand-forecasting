# Matrices have one row per home and one column per hour. No 4-million-row joins.
list2env(readRDS("data/static.rds"),environment())
list2env(readRDS("data/power.rds"),environment())
N <- nrow(homes)
county <- match(homes$county,counties)
hr <- (0:743)%%24
weekend <- as.integer(as.integer(format(as.Date(substr(dates,1,10)),"%u"))>=6)
T0 <- t(W[,"temp",])
temp4 <- Reduce("+",lapply(0:3,function(k) T0[,pmax(1,1:744-k)]))/4
A <- homes$ac
S <- homes$setting
I0 <- homes$ceiling
low <- I0 %in% c("Uninsulated","R-7","R-13")
eligible <- S==70 & A!="None"
insvalue <- function(z) ifelse(z=="None",-1,ifelse(z=="Uninsulated",0,as.numeric(sub("R-","",ifelse(grepl("^R-",z),z,"0")))))
# Cooling efficiency is coded separately for central and room units.
make_x <- function(hours,shift=0,setting=S,ac=A,ins=I0) {
  h <- hr[hours]
  temp <- as.vector(T0[county,hours,drop=FALSE])+shift
  gap <- pmax(0,temp-(setting-32)*5/9)*(ac!="None")
  rating <- as.numeric(sub(".* ","",ifelse(grepl("[0-9]$",ac),ac,"0")))
  x <- cbind(Temperature=temp,Temperature4h=as.vector(temp4[county,hours,drop=FALSE])+shift,
      Humidity=as.vector(t(W[,"humidity",])[county,hours,drop=FALSE]),
      Wind=as.vector(t(W[,"wind",])[county,hours,drop=FALSE]),
      CoolingGap=gap,GapByArea=gap*homes$area,
      FloorArea=homes$area,Occupants=homes$people,Setpoint=setting,
      CentralSEER=rating*grepl("^AC,",ac),RoomEER=rating*grepl("^Room",ac),
      HeatPump=as.numeric(ac=="Heat Pump"),CeilingR=insvalue(ins),
      HotHumid=as.numeric(homes$zone=="Hot-Humid"),
      HourSin=rep(sin(h*pi/12),each=N),HourCos=rep(cos(h*pi/12),each=N),
      HourSin2=rep(sin(h*pi/6),each=N),HourCos2=rep(cos(h*pi/6),each=N),
      Weekend=rep(weekend[hours],each=N))
  stopifnot(nrow(x)==N*length(hours),all(is.finite(x)))
  x
}
chunks <- function(hours) split(hours,ceiling(seq_along(hours)/24))
train_model <- function(method,hours) {
  if(method=="linear"){
    xx <- xy <- 0
    for(h in chunks(hours)){
      x <- cbind(1,make_x(h))
      xx <- xx+crossprod(x)
      xy <- xy+crossprod(x,as.vector(use[,h]))
    }
    return(solve(xx,xy))
  }
  x <- make_x(hours)
  y <- as.vector(use[,hours])
  if(method=="forest"){
    # Each tree draws a different random subset from the full training period.
    return(ranger::ranger(x=x,y=y,num.trees=80,mtry=7,max.depth=15,
      min.node.size=10,sample.fraction=.025,replace=FALSE,oob.error=FALSE,
      seed=42,num.threads=3))
  }
  d <- xgboost::xgb.DMatrix(x,label=y)
  rm(x,y);gc()
  xgboost::xgb.train(params=list(objective="reg:squarederror",tree_method="hist",
     max_bin=128,max_depth=7,eta=.09,nthread=5),data=d,nrounds=150,verbose=0)
}
estimate <- function(model,method,x){
  pred <- switch(method,linear=cbind(1,x)%*%model,forest=predict(model,data=x,num.threads=4)$predictions,boost=predict(model,x))
  matrix(pmax(as.numeric(pred),0),nrow=N)
}
