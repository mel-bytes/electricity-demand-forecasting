source("features.R")
# Within each hour compare homes after removing the common hourly mean.
# Accumulate cross-products one hour at a time instead of building a large design matrix.
system <- relevel(factor(ifelse(grepl("^Room",A),"Room AC",A)),"AC, SEER 10")
ceiling <- relevel(factor(I0),"R-13")
static <- model.matrix(~area+people+setting+system+ceiling,homes)[,-1,drop=FALSE]
Z <- scale(static,scale=FALSE)
design <- function(i) {
  a <- W[i,,county]
  a[2,] <- a[2,]/10
  cbind(t(a-rowMeans(a)),Z)
}
xx <- xy <- 0
for(i in 1:744){
  X <- design(i)
  xx <- xx+crossprod(X)
  xy <- xy+crossprod(X,use[,i]-mean(use[,i]))
}
bread <- solve(xx)
b <- drop(bread%*%xy)
# Cluster by county so correlated readings within a county share one cluster.
score <- 0
for(i in 1:744){
  X <- design(i)
  e <- use[,i]-mean(use[,i])-drop(X%*%b)
  score <- score + rowsum(X*e,county)
}
G <- nrow(score)
V <- bread%*%crossprod(score)%*%bread*G/(G-1)*(length(use)-1)/(length(use)-744-ncol(X))
se <- sqrt(diag(V))
p <- 2*pt(-abs(b/se),G-1)
q <- qt(.975,G-1)
labels <- c("Temperature (+1 °C)","Humidity (+10 points)","Wind (+1 m/s)","Area (+1,000 ft²)",
  "Occupancy (+1 person)","Cooling setpoint (+1 °F)",paste(levels(system)[-1],"vs AC SEER 10"),
  paste("Ceiling",levels(ceiling)[-1],"vs R-13"))
r <- data.frame(term=labels,estimate=b,lower=b-q*se,upper=b+q*se,p_value=p,holm=p.adjust(p,"holm"))
print(r)
write.csv(r,"regression.csv",row.names=FALSE)
compare <- function(group,first,second,i,j,estimate){
  data.frame(group,first,second,n1=sum(i),n2=sum(j),mean1=mean(use[i,]),mean2=mean(use[j,]),
   cooling1=mean(cool[i,]),cooling2=mean(cool[j,]),difference=mean(use[j,])-mean(use[i,]),adjusted=unname(estimate))
}
pairs <- rbind(
  compare("Cooling setpoint","70 °F","72 °F",eligible,S==72 & A!="None",2*b[6]),
  compare("Central AC","SEER 10","SEER 15",A=="AC, SEER 10",A=="AC, SEER 15",b["systemAC, SEER 15"]),
  compare("Ceiling insulation","R-13","R-30",I0=="R-13",I0=="R-30",b["ceilingR-30"]))
stopifnot(!anyNA(pairs))
write.csv(pairs,"comparisons.csv",row.names=FALSE)
area <- cut(homes$area,c(-Inf,1.5,2.5,Inf),right=FALSE,labels=c("Under 1,500","1,500 to 2,499","2,500 or more"))
by_group <- function(x,variable) do.call(rbind,lapply(split(seq_len(N),x),function(i){
  data.frame(variable,buildings=length(i),mean_kwh=mean(use[i,]),per_person=mean(use[i,])/mean(homes$people[i]))
}))
grouped <- rbind(by_group(area,"Floor area (ft²)"),by_group(homes$people,"Occupants"))
grouped$category <- rownames(grouped)
grouped$category[grouped$category=="10"] <- "10+"
write.csv(grouped,"households.csv",row.names=FALSE)
at <- which.max(colSums(use))
above <- use[,at]>mean(use[,at])
target <- above & low
audit <- data.frame(above=sum(above),target=sum(target),target_share=sum(use[target,at])/sum(use[,at]),
  ac=sum(A=="AC, SEER 10"),ac_cooling=sum(cool[A=="AC, SEER 10",]),low=sum(low),eligible=sum(eligible),
  cooling_share=sum(cool)/sum(use),peak_cooling=sum(cool[,at])/sum(use[,at]),gap=1-pairs$mean2[1]/pairs$mean1[1])
print(audit)
write.csv(audit,"audit.csv",row.names=FALSE)
