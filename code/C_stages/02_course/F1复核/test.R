source("models.R",encoding="UTF-8")
cv=read.csv("training.csv");locked=read.csv("locked.csv")
stopifnot(all(locked$mode%in%cv$mode))
prev=read.csv("../adjusted_predictions.csv")
stopifnot(identical(test$appid,prev$appid))
ps=data.frame(appid=test$appid,truth=test$high_rating_90,known=test$pub%in%train$pub,
              previous=prev$share_clean_tags_pub)
cl=parallel::makeCluster(4,outfile="test.log")
parallel::clusterEvalQ(cl,{source("models.R",encoding="UTF-8");NULL})
pred=tryCatch(parallel::parLapplyLB(cl,modes,function(md)fit1(0,md,TRUE),chunk.size=1),finally=parallel::stopCluster(cl))
for(i in seq_along(modes))ps[[modes[i]]]=pred[[i]]
out(ps,"predictions")
source("check.R",encoding="UTF-8")
