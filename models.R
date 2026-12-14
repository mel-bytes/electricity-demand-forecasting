library(xgboost)
library(ranger)
source("features.R")
set.seed(42)
test <- 577:744
actual <- use[,test]
P <- data.frame(actual=colSums(actual))
methods <- c(linear="Linear regression",forest="Random forest",boost="XGBoost")
scores <- NULL
for(m in names(methods)){
  cat(m,date(),"\n")
  model <- train_model(m,1:576)
  yhat <- do.call(cbind,lapply(chunks(test),function(i) estimate(model,m,make_x(i))))
  P[[m]] <- colSums(yhat)
  err <- yhat-actual
  result <- data.frame(model=methods[[m]],rmse=sqrt(mean(err^2)),mae=mean(abs(err)),
      hourly_rmse=sqrt(mean((P[[m]]-P$actual)^2)),
      predicted_peak=max(P[[m]]),peak_error=max(P[[m]])-max(P$actual))
  print(result)
  if(m=="boost") write.csv(as.data.frame(xgb.importance(model=model))[,1:2],"gain_raw.csv",row.names=FALSE)
  scores <- rbind(scores,result)
  rm(model);gc()
}
write.csv(scores,"scores.csv",row.names=FALSE)
write.csv(P,"validation.csv",row.names=FALSE)
best <- names(methods)[which.min(scores$hourly_rmse)]
cat("Refitting",best,date(),"\n")
model <- train_model(best,1:744)
saveRDS(list(model=model,method=best),"data/fit.rds")
