# Run from the project directory. Cache each source file so downloads can resume.
library(nanoparquet)
library(data.table)
base <- "https://intro-datascience.s3.us-east-2.amazonaws.com/SC-data/"
for (sub in c("meters","weather","local_hours")) dir.create(file.path("data",sub),recursive=TRUE,showWarnings=FALSE)
fetch <- function(url,path) {
  if (file.exists(path)) return(invisible(path))
  for (attempt in 1:3) {
    tmp <- paste0(path,".part")
    ok <- try(download.file(paste0(base,url),tmp,mode="wb",quiet=TRUE),silent=TRUE)
    if (isTRUE(ok==0) && file.rename(tmp,path)) return(invisible(path))
    Sys.sleep(attempt)
  }
  stop("Download failed. Rerun to resume at ",url)
}
fetch("static_house_info.parquet","data/static_house_info.parquet")
s <- as.data.frame(read_parquet("data/static_house_info.parquet"))
homes <- data.frame(id=s$bldg_id,county=s$in.county,zone=s$in.building_america_climate_zone,
  area=s$in.sqft/1000,people=as.numeric(sub("[+]","",s$in.occupants)),
  setting=as.numeric(sub("F","",s$in.cooling_setpoint)),ac=s$in.hvac_cooling_efficiency,
  ceiling=s$in.insulation_ceiling)
stopifnot(nrow(homes)==5710,!anyDuplicated(homes$id),!anyNA(homes),all(s$in.state=="SC"))
counties <- sort(unique(homes$county))
clock <- as.POSIXct("2018-07-01",tz="UTC")+3600*(0:743)
dates <- format(clock,"%Y-%m-%d %H:%M:%S",tz="UTC")
weather <- lapply(counties,function(code){
  file <- paste0("data/weather/",code,".csv")
  fetch(paste0("weather/2023-weather-data/",code,".csv"),file)
  w <- fread(file,select=1:4,colClasses="character",data.table=FALSE)
  i <- match(dates,w[[1]])
  stopifnot(!anyNA(i),sum(w[[1]] %in% dates)==744)
  cbind(temp=as.numeric(w[i,2]),humidity=as.numeric(w[i,3]),wind=as.numeric(w[i,4]))
})
W <- simplify2array(weather)
stopifnot(all(is.finite(W)),length(counties)==46)
saveRDS(list(homes=homes,dates=dates,counties=counties,W=W),"data/static.rds")
# Process a single meter at a time. Source rows are not in chronological order.
extract <- function(id) {
  dest <- paste0("data/local_hours/",id,".rds")
  if(file.exists(dest)) return(invisible(NULL))
  file <- paste0("data/meters/",id,".parquet")
  fetch(paste0("2023-houseData/",id,".parquet"),file)
  m <- as.data.frame(read_parquet(file))
  meter_clock <- clock+4*3600 # July in South Carolina is UTC-4. Weather uses local clock labels.
  i <- match(meter_clock,m$time)
  cols <- grep("^out[.]electricity[.].*[.]energy_consumption$",names(m))
  stopifnot(!anyNA(i),sum(m$time %in% meter_clock)==744,length(cols)==24)
  v <- cbind(use=rowSums(m[i,cols])-m$out.electricity.pv.energy_consumption[i],cool=m$out.electricity.cooling.energy_consumption[i])
  stopifnot(all(is.finite(v)),all(v>=0),all(v[,1]+1e-8>=v[,2]),all(m$out.electricity.pv.energy_consumption[i]<=0))
  saveRDS(v,paste0(dest,".tmp"))
  stopifnot(file.rename(paste0(dest,".tmp"),dest))
}
for(id in homes$id) extract(id)
N <- nrow(homes)
use <- cool <- matrix(NA_real_,N,744)
for(i in seq_len(N)) {
  v <- readRDS(paste0("data/local_hours/",homes$id[i],".rds"))
  use[i,] <- v[,1]; cool[i,] <- v[,2]
}
stopifnot(length(use)==4248240,all(is.finite(use)),all(is.finite(cool)))
saveRDS(list(use=use,cool=cool),"data/power.rds",compress=FALSE)
print(c(N,length(use),sum(use),max(colSums(use))))
